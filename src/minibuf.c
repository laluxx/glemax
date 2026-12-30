#include "event_loop.h"
#include "hooks.h"
#include "visit.h"
#include "minibuf.h"
#include "kmacro.h"
#include "tables.h"
#include "vertico.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "completion.h"
#include "edit.h"
#include "faces.h"
#include "frame.h"
#include "glemax.h"
#include "function_keys.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "monad_image.h"
#include "rope.h"
#include "textprop.h"
#include "theme.h"
#include "trace.h"
#include "util.h"
#include "window.h"
#include "wm.h"
#include <ctype.h>
#include <dirent.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>

typedef struct {
  int type_face;
  int value_face;
  int documentation_face;
  int path_face;
  size_t type_chars;
  size_t value_start;
  size_t value_chars;
  size_t documentation_start;
  size_t documentation_chars;
} VariableCompletionStyle;

#define LIBRARY_SUMMARY_CACHE_SIZE 256
typedef struct {
  char *path;
  char *summary;
  time_t mtime;
  off_t size;
} LibrarySummaryCacheEntry;

static LibrarySummaryCacheEntry
    library_summary_cache[LIBRARY_SUMMARY_CACHE_SIZE];
static size_t library_summary_cache_next;

typedef struct {
  int type_face;
  int documentation_face;
  size_t type_chars;
  size_t documentation_start;
  size_t documentation_chars;
} FunctionCompletionStyle;

static char *expand_tilde(const char *path);
static char *variable_completion_description(const char *name,
                                             VariableCompletionStyle *style);
static char *function_completion_description(const char *name,
                                             FunctionCompletionStyle *style);
static size_t completion_char_count(const char *text, size_t byte_length);
static void truncate_completion_text(char **text, size_t max_chars);
static void truncate_completion_text_end(char **text, size_t max_chars);

// Global completion state
static Lisp completion_collection = NULL;
static Lisp completion_predicate = NULL;
static bool vertico_profile_active = false;
static double vertico_annotation_profile_ms = 0.0;
static size_t vertico_annotation_profile_calls = 0;
static double vertico_variable_lookup_profile_ms = 0.0;
static double vertico_value_format_profile_ms = 0.0;
static double vertico_documentation_profile_ms = 0.0;
static double vertico_symbol_profile_ms = 0.0;
static double vertico_binding_read_profile_ms = 0.0;
static double vertico_buffer_value_profile_ms = 0.0;
static Lisp all_completions_internal(const char *input, Lisp collection);
static bool is_exact_completion(const char *string, Lisp collection);
static void insert_completion_into_minibuffer(const char *completion);

static double vertico_profile_elapsed_ms(struct timespec start) {
  struct timespec end;
  clock_gettime(CLOCK_MONOTONIC, &end);
  return (double)(end.tv_sec - start.tv_sec) * 1000.0 +
         (double)(end.tv_nsec - start.tv_nsec) / 1000000.0;
}

static void vertico_profile_annotation(struct timespec start) {
  vertico_annotation_profile_ms += vertico_profile_elapsed_ms(start);
  vertico_annotation_profile_calls++;
}

// State for blocking minibuffer read
static bool minibuffer_exit_requested = false;
static bool minibuffer_abort_requested = false;
static char *minibuffer_result = NULL;

// Caches
bool frame_resized_since_last_complete = false;
static int last_completion_column_count = 0;
static int last_completion_count = 0;
static size_t last_completion_max_len = 0;
static MinibufferCompletionDisplay completion_display =
    MINIBUFFER_COMPLETION_STANDARD;
/* `read-file-name' supplies an optional directory argument.  Keep it active
 * only for the duration of that synchronous minibuffer read so the same
 * completion provider can still be called directly with default-directory. */
static const char *file_name_completion_base_directory = NULL;
/* Set by the caller for one read: whether input that matches no candidate may
 * be submitted, as when naming a buffer to create, and the default value. */
static bool completion_accepts_new_input = false;
static const char *completion_default = NULL;

void minibuffer_set_read_options(bool accept_new_input,
                                 const char *default_value) {
  completion_accepts_new_input = accept_new_input;
  completion_default = default_value;
}

static Lisp completion_history = NULL;

const MinibufferCompletion *minibuffer_completion(void) {
  static MinibufferCompletion completion;
  completion = (MinibufferCompletion){
      .collection = completion_collection,
      .history = completion_history,
      .directory = file_name_completion_base_directory,
      .initial = completion_default,
      .requires_match =
          !completion_accepts_new_input &&
          !file_name_completion_base_directory &&
          completion_display != MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA};
  return &completion;
}

Lisp minibuffer_completion_matches(const char *input) {
  return all_completions_internal(input, completion_collection);
}

bool minibuffer_completion_test(const char *input) {
  return is_exact_completion(input, completion_collection);
}

static char *abbreviate_home_path(const char *path) {
  if (!path)
    return NULL;
  const char *home = getenv("HOME");
  if (!home || !*home)
    return strdup(path);
  size_t home_length = strlen(home);
  while (home_length > 1 && home[home_length - 1] == '/')
    home_length--;
  if (strncmp(path, home, home_length) != 0 ||
      (path[home_length] != '/' && path[home_length] != '\0'))
    return strdup(path);
  size_t suffix_length = strlen(path + home_length);
  char *result = malloc(suffix_length + 2);
  if (!result)
    return strdup(path);
  result[0] = '~';
  memcpy(result + 1, path + home_length, suffix_length + 1);
  return result;
}

static Lisp file_name_completion_candidates(const char *directory_name) {
  Lisp result = LISP_NIL;
  DIR *directory =
      opendir(directory_name && *directory_name ? directory_name : ".");
  if (!directory)
    return result;
  struct dirent *entry;
  while ((entry = readdir(directory)) != NULL) {
    if (!strcmp(entry->d_name, ".") || !strcmp(entry->d_name, ".."))
      continue;
    Lisp name = lisp_from_locale_string(entry->d_name);
    Lisp next = lisp_cons(name, result);
    lisp_drop(&name);
    lisp_drop(&result);
    result = next;
  }
  closedir(directory);
  return result;
}

/* Build candidates for the directory named by INPUT.  A static list made
 * from `default-directory' is not enough: after typing "./" or "/tmp/", the
 * completion table must rescan that directory and preserve the path prefix
 * in every candidate. */
static Lisp file_name_completion_collection(const char *input) {
  const char *slash = strrchr(input, '/');
  size_t prefix_len = slash ? (size_t)(slash - input + 1) : 0;
  char *display_prefix = strndup(input, prefix_len);
  if (!display_prefix)
    return lisp_own(LISP_NIL);

  Lisp default_directory =
      lisp_variable_ref(lisp_c_lookup("default-directory"));
  char *default_text = lisp_is_string(default_directory)
                           ? lisp_to_locale_string(default_directory)
                           : strdup("./");
  lisp_drop(&default_directory);
  char *expanded_default = expand_tilde(default_text ? default_text : "./");
  free(default_text);
  default_text = expanded_default ? expanded_default : strdup("./");
  const char *base_directory = file_name_completion_base_directory
                                   ? file_name_completion_base_directory
                                   : default_text;

  char *scan_directory = NULL;
  if (prefix_len == 0) {
    scan_directory = strdup(base_directory);
  } else {
    char *raw_directory = strndup(input, prefix_len);
    char *expanded = raw_directory ? expand_tilde(raw_directory) : NULL;
    if (expanded && expanded[0] == '/') {
      scan_directory = strdup(expanded);
    } else if (expanded) {
      size_t need = strlen(base_directory) + strlen(expanded) + 2;
      scan_directory = malloc(need);
      if (scan_directory)
        snprintf(scan_directory, need, "%s/%s", base_directory, expanded);
    }
    free(raw_directory);
    free(expanded);
  }
  free(default_text);

  Lisp names = file_name_completion_candidates(scan_directory);
  Lisp result = lisp_own(LISP_NIL);
  for (Lisp tail = names; lisp_is_pair(tail); tail = lisp_cdr(tail)) {
    Lisp name = lisp_car(tail);
    char *entry = lisp_to_locale_string(name);
    if (!entry) {
      lisp_drop(&name);
      continue;
    }

    size_t candidate_len = prefix_len + strlen(entry) + 2;
    char *candidate = malloc(candidate_len);
    if (candidate) {
      memcpy(candidate, display_prefix, prefix_len);
      strcpy(candidate + prefix_len, entry);

      /* Keep directory candidates navigable with another slash, just
       * like Emacs' file-name completion table. */
      if (scan_directory) {
        size_t path_len = strlen(scan_directory) + strlen(entry) + 2;
        char *stat_path = malloc(path_len);
        if (stat_path) {
          struct stat st;
          snprintf(stat_path, path_len, "%s/%s", scan_directory, entry);
          size_t current_len = strlen(candidate);
          if (stat(stat_path, &st) == 0 && S_ISDIR(st.st_mode)) {
            candidate[current_len] = '/';
            candidate[current_len + 1] = '\0';
          }
          free(stat_path);
        }
      }

      Lisp value = lisp_from_locale_string(candidate);
      Lisp cell = lisp_cons(value, result);
      lisp_drop(&value);
      lisp_drop(&result);
      result = cell;
      free(candidate);
    }
    free(entry);
    lisp_drop(&name);
  }
  lisp_drop(&names);
  free(scan_directory);
  free(display_prefix);
  return result;
}

static Lisp file_name_completion_display_names(Lisp matches,
                                               const char *input) {
  const char *slash = strrchr(input, '/');
  size_t prefix_len = slash ? (size_t)(slash - input + 1) : 0;
  if (!prefix_len || !lisp_is_pair(matches))
    return lisp_own(matches);

  Lisp reversed = lisp_own(LISP_NIL);
  for (Lisp cursor = lisp_own(matches); lisp_is_pair(cursor);) {
    Lisp item = lisp_car(cursor);
    Lisp next = lisp_cdr(cursor);
    Lisp display = lisp_own(item);
    char *candidate = lisp_is_string(item) ? lisp_to_locale_string(item) : NULL;
    if (candidate && strncmp(candidate, input, prefix_len) == 0)
      display = lisp_from_locale_string(candidate + prefix_len);
    free(candidate);
    Lisp cell = lisp_cons(display, reversed);
    lisp_drop(&display);
    lisp_drop(&item);
    lisp_drop(&reversed);
    lisp_drop(&cursor);
    reversed = cell;
    cursor = next;
  }
  Lisp result = lisp_reverse(reversed);
  lisp_drop(&reversed);
  return result;
}

static Lisp lisp_file_name_completion(Lisp string, Lisp predicate,
                                      Lisp action) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("file-name-completion", 1, string);
  char *input = lisp_to_locale_string(string);
  if (!input)
    return lisp_own(LISP_NIL);
  char *display_input = strdup(input);

  Lisp collection = file_name_completion_collection(input);
  Lisp pattern = lisp_from_locale_string(input);
  free(input);
  if (!pattern) {
    lisp_drop(&collection);
    free(display_input);
    return lisp_own(LISP_NIL);
  }

  GlemaxCompletionAction kind = GLEMAX_COMPLETION_TRY;
  if (lisp_is_true(action)) {
    kind = GLEMAX_COMPLETION_ALL;
  } else if (lisp_is_symbol(action) &&
             strcmp(lisp_symbol_name(action), "lambda") == 0) {
    kind = GLEMAX_COMPLETION_TEST;
  }

  Lisp result = NULL;
  monad_error_t error = {0};
  monad_status_t status = glemax_completion(
      lisp_space(), kind, pattern, collection, predicate,
      lisp_get_bool("completion-ignore-case", false), &result, &error);
  lisp_drop(&pattern);
  lisp_drop(&collection);
  if (status != MONAD_OK) {
    free(display_input);
    lisp_misc_error("file-name-completion", error.message, LISP_NIL);
    return lisp_own(LISP_NIL);
  }
  if (kind == GLEMAX_COMPLETION_ALL && lisp_is_pair(result) && display_input) {
    Lisp display = file_name_completion_display_names(result, display_input);
    lisp_drop(&result);
    result = display;
  }
  free(display_input);
  return result ? result : lisp_own(LISP_NIL);
}

/* C-g in the minibuffer ends the command that is reading. */
static void quit_unless(const char *input) {
  if (!input && (!batch_mode || kmacro_executing()))
    lisp_throw("quit", LISP_NIL);
}

/* (read-file-name--read PROMPT &optional DIRECTORY INITIAL); completion.el
 * makes `read-file-name' of it. */
static Lisp lisp_read_file_name(Lisp prompt, Lisp directory, Lisp initial) {
  if (!lisp_is_string(prompt))
    lisp_wrong_type_arg("read-file-name", 1, prompt);
  char *prompt_text = lisp_to_locale_string(prompt);
  char *directory_text = NULL;
  if (lisp_is_string(directory)) {
    directory_text = lisp_to_locale_string(directory);
  } else if (LISP_UNBOUND_P(directory) || lisp_nil_p(directory)) {
    Lisp default_directory =
        lisp_variable_ref(lisp_c_lookup("default-directory"));
    if (lisp_is_string(default_directory))
      directory_text = lisp_to_locale_string(default_directory);
    lisp_drop(&default_directory);
  }
  /* Keep the file table owned by init.mon: it is the editor's completion
   * policy boundary, and forwards the actual directory scan to the native
   * file-name-completion primitive.  Passing lisp_c_lookup() directly here
   * would pass the symbol itself as the collection, yielding no candidates. */
  Lisp completion_name = lisp_c_lookup("completion--file-name-table");
  Lisp completion = lisp_variable_ref(completion_name);
  lisp_drop(&completion_name);
  if (!lisp_is_procedure(completion)) {
    lisp_drop(&completion);
    completion_name = lisp_c_lookup("file-name-completion");
    completion = lisp_variable_ref(completion_name);
    lisp_drop(&completion_name);
  }
  Lisp history = lisp_from_locale_symbol("file-name-history");
  file_name_completion_base_directory = directory_text;
  char *initial_directory =
      directory_text ? abbreviate_home_path(directory_text) : NULL;
  if (initial_directory) {
    size_t length = strlen(initial_directory);
    if (length && initial_directory[length - 1] != '/') {
      char *grown = realloc(initial_directory, length + 2);
      if (grown) {
        initial_directory = grown;
        initial_directory[length] = '/';
        initial_directory[length + 1] = '\0';
      }
    }
  }
  if (lisp_is_string(initial)) {
    char *whole;
    if (asprintf(&whole, "%s%s", initial_directory ? initial_directory : "",
                 lisp_c_string(initial)) < 0)
      abort();
    free(initial_directory);
    initial_directory = whole;
  }
  char *input = read_from_minibuffer_with_completion_display(
      prompt_text ? prompt_text : "File: ", initial_directory, completion,
      LISP_NIL, history, MINIBUFFER_COMPLETION_FILE_MARGINALIA);
  file_name_completion_base_directory = NULL;
  free(initial_directory);
  free(prompt_text);
  free(directory_text);
  lisp_drop(&completion);
  quit_unless(input);
  Lisp result = lisp_from_locale_string(input ? input : "");
  free(input);
  return result;
}

/* This name is known before completion.el, which has what it does. */
static Lisp read_file_name(Lisp prompt, Lisp directory, Lisp standard,
                           Lisp must_match, Lisp initial, Lisp predicate) {
  Lisp arguments[] = {prompt, directory, standard, must_match, initial,
                      predicate};
  for (int i = 0; i < 6; i++)
    if (!arguments[i])
      arguments[i] = LISP_NIL;
  return lisp_call_named("read-file-name-default", 6, arguments);
}

/* The minibuffer used to obtain this map from the legacy script layer.  The
 * native Monad image intentionally does not load that compatibility file, so
 * keep the small, essential map in the editor bootstrap itself. */
static KeyChordMap minibuffer_keymap;
static bool minibuffer_keymap_ready = false;

static void init_minibuffer_keymap(void) {
  if (minibuffer_keymap_ready)
    return;
  keymap_init(&minibuffer_keymap);

  static const struct {
    const char *notation;
    const char *command;
  } bindings[] = {
      {"TAB", "minibuffer-complete"},
      {"RET", "minibuffer-complete-and-exit"},
      {"M-RET", "minibuffer-choose-completion"},
      {"C-RET", "minibuffer-choose-completion"},
      {"<up>", "minibuffer-previous-completion"},
      {"<down>", "minibuffer-next-completion"},
      {"C-p", "minibuffer-previous-completion"},
      {"C-n", "minibuffer-next-completion"},
      {"M-p", "previous-history-element"},
      {"M-n", "next-history-element"},
      {"C-g", "keyboard-quit"},
  };

  for (size_t i = 0; i < sizeof(bindings) / sizeof(bindings[0]); ++i) {
    bool found = false;
    Lisp command = lisp_lookup(bindings[i].command, &found);
    if (found && lisp_is_procedure(command)) {
      LispNativeCommandAction native = NULL;
      monad_value_t *procedure = monad_value_for_scheme_proc(command);
      if (lisp_native_command_action(bindings[i].command, &native))
        (void)keychord_bind_native_named(
            &minibuffer_keymap, bindings[i].notation, native, procedure,
            bindings[i].command, NULL, PRESS | REPEAT);
      else if (procedure)
        (void)keychord_bind_monad_named(
            &minibuffer_keymap, bindings[i].notation, procedure,
            bindings[i].command, NULL, PRESS | REPEAT);
      if (procedure)
        monad_value_release(procedure);
    }
    lisp_drop(&command);
  }
  minibuffer_keymap_ready = true;
}

#define DEFAULT_HISTORY_LENGTH 100

/// History

static HistoryState *history_states = NULL;
static HistoryState *active_history_state = NULL;

static HistoryState *get_or_create_history_state(Lisp history_var) {
  // Search for existing state
  HistoryState *state = history_states;
  while (state) {
    if (lisp_is_eq(state->history_var, history_var)) {
      return state;
    }
    state = state->next;
  }

  // Create new state
  state = calloc(1, sizeof(HistoryState));
  state->history_var = history_var;
  state->current_position = -1;
  state->original_input = NULL;
  state->next = history_states;
  history_states = state;

  // Protect the symbol from GC
  lisp_gc_protect_object(history_var);

  return state;
}

// Helper: Get the Scheme variable for a history symbol
static Lisp get_history_variable(Lisp history_sym) {
  Lisp var = lisp_module_variable(lisp_current_module(), history_sym);

  // If variable doesn't exist, create it with an empty list
  if (lisp_is_false(var)) {
    char *sym_name = lisp_to_locale_string(lisp_symbol_to_string(history_sym));
    lisp_c_define(sym_name, LISP_NIL);
    free(sym_name);
    var = lisp_module_variable(lisp_current_module(), history_sym);
  }

  return var;
}

// Helper: Get history list from variable
static Lisp get_history_list(Lisp history_sym) {
  Lisp var = get_history_variable(history_sym);
  Lisp value = lisp_variable_ref(var);

  // Ensure it's a list
  if (!lisp_is_true(lisp_list_p(value))) {
    lisp_variable_set_x(var, LISP_NIL);
    return LISP_NIL;
  }

  return value;
}

// Helper: Set history list
static void set_history_list(Lisp history_sym, Lisp new_list) {
  Lisp var = get_history_variable(history_sym);
  lisp_variable_set_x(var, new_list);
}

void add_to_history(Lisp history_sym, const char *value) {
  if (!value || *value == '\0') {
    return; // Don't add empty strings
  }

  Lisp history = get_history_list(history_sym);
  Lisp value_lisp = lisp_from_locale_string(value);

  // Check if this is a duplicate of the most recent entry
  if (lisp_is_pair(history)) {
    Lisp head = lisp_car(history);
    if (lisp_is_string(head)) {
      char *head_str = lisp_to_locale_string(head);
      bool is_duplicate = strcmp(head_str, value) == 0;
      free(head_str);
      if (is_duplicate) {
        return; // Don't add duplicates
      }
    }
  }

  // Add to front of list
  history = lisp_cons(value_lisp, history);

  // Trim if too long
  int max_length = DEFAULT_HISTORY_LENGTH;

  // Try to get history-length variable if it exists
  Lisp history_length_var = lisp_module_variable(
      lisp_current_module(), lisp_from_locale_symbol("history-length"));
  if (lisp_is_true(history_length_var) &&
      lisp_is_true(lisp_variable_bound_p(history_length_var))) {
    Lisp length_val = lisp_variable_ref(history_length_var);
    if (lisp_is_integer(length_val)) {
      max_length = lisp_to_int(length_val);
    }
  }

  int length = (int)lisp_length(history);

  if (length > max_length) {
    // Take only the first max_length elements
    Lisp trimmed = LISP_NIL;
    Lisp tail = history;
    for (int i = 0; i < max_length && lisp_is_pair(tail); i++) {
      trimmed = lisp_cons(lisp_car(tail), trimmed);
      tail = lisp_cdr(tail);
    }
    history = lisp_reverse(trimmed);
  }

  set_history_list(history_sym, history);
}

char *get_history_element(Lisp history_sym, int offset) {
  Lisp history = get_history_list(history_sym);

  if (offset < 0) {
    return NULL;
  }

  // Walk the list to the offset
  Lisp tail = history;
  for (int i = 0; i < offset && lisp_is_pair(tail); i++) {
    tail = lisp_cdr(tail);
  }

  if (!lisp_is_pair(tail)) {
    return NULL;
  }

  Lisp elem = lisp_car(tail);
  if (!lisp_is_string(elem)) {
    return NULL;
  }

  return lisp_to_locale_string(elem);
}

int get_history_position(Lisp caller_func) {
  HistoryState *state = get_or_create_history_state(caller_func);
  return state->current_position;
}

void set_history_position(Lisp caller_func, int pos) {
  HistoryState *state = get_or_create_history_state(caller_func);
  state->current_position = pos;
}

static int get_history_length(Lisp history_sym) {
  Lisp history = get_history_list(history_sym);
  return (int)lisp_length(history);
}

// Save original input when starting to browse history
static void save_original_input(Lisp caller_func, const char *input) {
  HistoryState *state = get_or_create_history_state(caller_func);
  if (state->original_input) {
    free(state->original_input);
  }
  state->original_input = strdup(input);
}

static char *get_original_input(Lisp caller_func) {
  HistoryState *state = get_or_create_history_state(caller_func);
  return state->original_input;
}

static void clear_original_input(Lisp caller_func) {
  HistoryState *state = get_or_create_history_state(caller_func);
  if (state->original_input) {
    free(state->original_input);
    state->original_input = NULL;
  }
}

static void minibuffer_previous_history_element(int n) {
  if (!selected_frame->wm.minibuffer_active || !active_history_state) {
    message("Not in minibuffer");
    return;
  }

  Lisp history_sym = active_history_state->history_var;
  int hist_len = get_history_length(history_sym);

  if (hist_len == 0) {
    message("No history");
    return;
  }

  int current_pos = get_history_position(history_sym);

  // If we're at the prompt (pos = -1), save current input
  if (current_pos == -1) {
    char *current_input = get_minibuffer_contents();
    save_original_input(history_sym, current_input);
    free(current_input);
    current_pos = -1;
  }

  // Move backward in history (toward older entries)
  int new_pos = current_pos + n;

  // Check if we're trying to go beyond the oldest entry
  if (new_pos >= hist_len) {
    new_pos = hist_len - 1;
    message("Beginning of history; no preceding item");

    if (current_pos == hist_len - 1) {
      return;
    }
  }

  if (new_pos < 0) {
    new_pos = 0;
  }

  // Get history element
  char *history_value = get_history_element(history_sym, new_pos);
  if (!history_value) {
    return;
  }

  // Update minibuffer contents
  Buffer *mb = selected_frame->wm.minibuffer_window->buffer;
  size_t prompt_end = 0;
  Lisp field_sym = lisp_from_locale_symbol("field");
  size_t total_len = rope_char_length(mb->rope);

  // Find where the prompt ends (last char with field property + 1)
  for (size_t i = 0; i < total_len; i++) {
    Lisp field = get_text_property(mb, i, field_sym);
    if (lisp_is_true(field)) {
      prompt_end = i + 1;
    } else {
      break;
    }
  }

  // Delete old input
  size_t old_len = total_len - prompt_end;
  if (old_len > 0) {
    remove_text_properties(mb, prompt_end, total_len);
    mb->rope = rope_delete_chars(mb->rope, prompt_end, old_len);
  }

  // Insert history value
  size_t new_len = strlen(history_value);
  mb->rope = rope_insert_chars(mb->rope, prompt_end, history_value, new_len);
  mb->pt = prompt_end + new_len;
  selected_frame->wm.minibuffer_window->point = mb->pt;

  set_history_position(history_sym, new_pos);
  free(history_value);
}

static void minibuffer_next_history_element(int n) {
  if (!selected_frame->wm.minibuffer_active || !active_history_state) {
    message("Not in minibuffer");
    return;
  }

  Lisp history_sym = active_history_state->history_var;
  int hist_len = get_history_length(history_sym);

  if (hist_len == 0) {
    message("No history");
    return;
  }

  int current_pos = get_history_position(history_sym);

  if (current_pos == -1) {
    message("End of history");
    return;
  }

  // Move forward in history
  int new_pos = current_pos - n;

  Buffer *mb = selected_frame->wm.minibuffer_window->buffer;
  size_t prompt_end = 0;
  Lisp field_sym = lisp_from_locale_symbol("field");
  size_t total_len = rope_char_length(mb->rope);

  // Find where the prompt ends (last char with field property + 1)
  for (size_t i = 0; i < total_len; i++) {
    Lisp field = get_text_property(mb, i, field_sym);
    if (lisp_is_true(field)) {
      prompt_end = i + 1;
    } else {
      break;
    }
  }

  // If we've gone past the newest entry, restore original input
  if (new_pos < 0) {
    char *original = get_original_input(history_sym);

    size_t old_len = total_len - prompt_end;
    if (old_len > 0) {
      remove_text_properties(mb, prompt_end, total_len);
      mb->rope = rope_delete_chars(mb->rope, prompt_end, old_len);
    }

    if (original && *original) {
      size_t new_len = strlen(original);
      mb->rope = rope_insert_chars(mb->rope, prompt_end, original, new_len);
      mb->pt = prompt_end + new_len;
    } else {
      mb->pt = prompt_end;
    }
    selected_frame->wm.minibuffer_window->point = mb->pt;

    set_history_position(history_sym, -1);
    clear_original_input(history_sym);
    return;
  }

  if (new_pos >= hist_len) {
    new_pos = hist_len - 1;
    message("Beginning of history; no preceding item");

    if (current_pos == hist_len - 1) {
      return;
    }
  }

  // Get history element
  char *history_value = get_history_element(history_sym, new_pos);
  if (!history_value) {
    return;
  }

  size_t old_len = total_len - prompt_end;
  if (old_len > 0) {
    remove_text_properties(mb, prompt_end, total_len);
    mb->rope = rope_delete_chars(mb->rope, prompt_end, old_len);
  }

  size_t new_len = strlen(history_value);
  mb->rope = rope_insert_chars(mb->rope, prompt_end, history_value, new_len);
  mb->pt = prompt_end + new_len;
  selected_frame->wm.minibuffer_window->point = mb->pt;

  set_history_position(history_sym, new_pos);
  free(history_value);
}

/// Minibuffer

void activate_minibuffer() {
  if (selected_frame->wm.minibuffer_active) {
    message("Command attempted to use minibuffer while in minibuffer");
    return;
  }

  selected_frame->wm.minibuffer_active = true;

  // Save window configuration before switching
  if (selected_frame->wm.saved_config.windows)
    free_window_configuration(&selected_frame->wm.saved_config);
  selected_frame->wm.saved_config = save_window_configuration();

  // Store the current window (for minibuffer highlight)
  selected_frame->wm.previous_window = selected_frame->wm.selected;

  // IMPORTANT: Reset all keychord states when entering minibuffer
  keychord_reset_state(&keymap);

  // Switch to minibuffer
  selected_frame->wm.selected->is_selected = false;
  selected_frame->wm.minibuffer_window->is_selected = true;
  selected_frame->wm.selected = selected_frame->wm.minibuffer_window;
  current_buffer = selected_frame->wm.minibuffer_window->buffer;
  current_buffer->pt = selected_frame->wm.minibuffer_window->point;
  reset_cursor_blink(current_buffer);

  init_minibuffer_keymap();

  /* If a future native init.mon defines minibuffer-mode, let it run, but
   * never require it for basic editing.  The essential bindings above are
   * then reinstalled so TAB cannot fall through to self-insert. */
  bool found = false;
  Lisp minibuffer_mode = lisp_lookup("minibuffer-mode", &found);
  if (found && lisp_is_procedure(minibuffer_mode)) {
    LISP_PROTECT(
        minibuffer_mode_frame,
        {
          Lisp result = lisp_call_0(minibuffer_mode);
          lisp_drop(&result);
        },
        { lisp_take_error(); });
  }
  lisp_drop(&minibuffer_mode);
  use_local_map(&minibuffer_keymap, current_buffer);
}

void deactivate_minibuffer() {
  if (!selected_frame->wm.minibuffer_active)
    return;
  run_hook("minibuffer-exit-hook");
  selected_frame->wm.minibuffer_active = false;
  vertico_reset();

  // Clear minibuffer content
  if (selected_frame->wm.minibuffer_window->buffer) {
    size_t len =
        rope_char_length(selected_frame->wm.minibuffer_window->buffer->rope);
    if (len > 0) {
      // Clear text properties BEFORE deleting the text
      clear_text_properties(selected_frame->wm.minibuffer_window->buffer);

      selected_frame->wm.minibuffer_window->buffer->rope = rope_delete_chars(
          selected_frame->wm.minibuffer_window->buffer->rope, 0, len);
    }
    selected_frame->wm.minibuffer_window->point = 0;
  }

  // Force minibuffer to recalculate and reset to single line height
  selected_frame->wm.minibuffer_grown_height = 0.0f;
  selected_frame->wm.minibuffer_window->height = selected_frame->line_height;
  wm_recalculate_layout();

  selected_frame->wm.minibuffer_window->is_selected = false;

  /* Drop the native minibuffer map before restoring the saved window
   * configuration.  The saved configuration will rebuild the ordinary
   * buffer-local keymap stack. */
  use_local_map(NULL, current_buffer);

  // Restore saved window configuration
  restore_window_configuration(&selected_frame->wm.saved_config);
  free_window_configuration(&selected_frame->wm.saved_config);

  selected_frame->wm.previous_window = NULL;
}

void keyboard_quit() {
  kmacro_abort();
  deactivate_mark();
  Window *selected = selected_frame->wm.selected;
  if (selected == selected_frame->wm.minibuffer_window ||
      selected->buffer == get_buffer("*Completions*")) {
    // Signal abort from minibuffer
    minibuffer_abort_requested = true;
    minibuffer_exit_requested = true;
    if (minibuffer_result) {
      free(minibuffer_result);
      minibuffer_result = NULL;
    }
  }
  message("Quit");
}

// Extract minibuffer contents (after the prompt)
char *get_minibuffer_contents() {
  Buffer *mb = selected_frame->wm.minibuffer_window->buffer;
  if (!mb)
    return strdup("");

  size_t total_len = rope_char_length(mb->rope);
  if (total_len == 0)
    return strdup("");
  size_t input_end = vertico_input_end(total_len);

  // Find where the prompt ends (last char with field property + 1)
  size_t prompt_end = 0;
  Lisp field_sym = lisp_from_locale_symbol("field");

  for (size_t i = 0; i < input_end; i++) {
    Lisp field = get_text_property(mb, i, field_sym);
    if (lisp_is_true(field)) {
      prompt_end = i + 1; // Update to position after this field char
    } else {
      break; // Stop at first non-field char
    }
  }

  // Extract text after prompt
  if (input_end < prompt_end)
    input_end = prompt_end;
  if (prompt_end >= input_end) {
    return strdup("");
  }

  size_t content_len = input_end - prompt_end;
  size_t buffer_size = content_len * 4 + 1;
  char *buffer = malloc(buffer_size);
  if (!buffer)
    return strdup("");

  size_t copied = rope_copy_chars(mb->rope, prompt_end, content_len, buffer,
                                  buffer_size - 1);
  buffer[copied] = '\0';

  return buffer;
}

/* The minibuffer input that choosing CANDIDATE stands for.  File names are
 * completed one directory at a time and listed without the directory already
 * typed, so that part of INPUT is kept.  Takes ownership of CANDIDATE. */
static char *completion_full_input(const char *input, char *candidate) {
  const char *slash = strrchr(input, '/');
  if (!candidate || !file_name_completion_base_directory || !slash)
    return candidate;
  size_t directory = (size_t)(slash - input) + 1;
  if (strncmp(candidate, input, directory) == 0)
    return candidate;
  char *full = malloc(directory + strlen(candidate) + 1);
  if (full) {
    memcpy(full, input, directory);
    strcpy(full + directory, candidate);
  }
  free(candidate);
  return full;
}

/// Completion

static Lisp completion_query(GlemaxCompletionAction action, Lisp string,
                             Lisp collection, Lisp predicate) {
  Lisp result = NULL;
  monad_error_t error = {0};
  /* A function can also be given by its name. */
  if (lisp_is_symbol(collection) && !lisp_nil_p(collection)) {
    bool bound = false;
    Lisp function = lisp_lookup(lisp_symbol_name(collection), &bound);
    if (bound && lisp_is_procedure(function)) {
      result = completion_query(action, string, function, predicate);
      lisp_drop(&function);
      return result;
    }
    lisp_drop(&function);
  }
  Lisp keys = NULL;
  if (lisp_is_host_ref(collection, "hash-table")) {
    if (action == GLEMAX_COMPLETION_TEST && !lisp_is_true(predicate) &&
        lisp_is_string(string))
      return lisp_bool(lisp_hash_table_has(
          collection, lisp_c_string(string),
          lisp_get_bool("completion-ignore-case", false)));
    collection = keys = lisp_hash_table_keys(collection, predicate);
    predicate = LISP_NIL;
  }
  monad_status_t status = glemax_completion(
      lisp_space(), action, string, collection, predicate,
      lisp_get_bool("completion-ignore-case", false), &result, &error);
  lisp_drop(&keys);
  if (status != MONAD_OK)
    lisp_misc_error("completion", error.message, LISP_NIL);
  return result;
}

static Lisp completion_query_text(GlemaxCompletionAction action,
                                  const char *string, Lisp collection) {
  Lisp text = lisp_string(string);
  Lisp result =
      completion_query(action, text, collection, completion_predicate);
  lisp_drop(&text);
  return result;
}

static Lisp try_completion_internal(const char *string, Lisp collection) {
  return completion_query_text(GLEMAX_COMPLETION_TRY, string, collection);
}

static Lisp all_completions_internal(const char *string, Lisp collection) {
  return completion_query_text(GLEMAX_COMPLETION_ALL, string, collection);
}

static bool is_exact_completion(const char *string, Lisp collection) {
  Lisp result =
      completion_query_text(GLEMAX_COMPLETION_TEST, string, collection);
  bool exact = lisp_is_true(result);
  lisp_drop(&result);
  return exact;
}

// Helper: find common prefix length between two strings
static size_t common_prefix_length(const char *s1, const char *s2) {
  size_t len = 0;
  while (s1[len] && s2[len] && tolower(s1[len]) == tolower(s2[len])) {
    len++;
  }
  return len;
}

static char *face_completion_description(const char *name) {
  const char *document = face_description(name);
  if (!document) {
    size_t length = strlen(name) + 18;
    char *fallback = malloc(length);
    if (!fallback)
      return strdup("Face used for this purpose.");
    snprintf(fallback, length, "Face used for %s.", name);
    return fallback;
  }

  size_t length = strlen(document);
  if (length <= 96)
    return strdup(document);

  char *short_document = malloc(100);
  if (!short_document)
    return strdup("Face description unavailable.");
  memcpy(short_document, document, 93);
  memcpy(short_document + 93, "...", 4);
  return short_document;
}

static char *scheme_value_description(Lisp value) {
  if (lisp_is_false(value))
    return strdup("nil");
  if (lisp_is_eq(value, LISP_T))
    return strdup("t");

  Lisp port = lisp_open_output_string();
  lisp_write(value, port);
  Lisp string = lisp_get_output_string(port);
  char *result = lisp_to_locale_string(string);
  if (!result)
    return strdup("nil");
  return result;
}

static size_t completion_char_count(const char *text, size_t byte_length);

/* Marginalia faces are presentation details, so they must not depend on a
 * particular user init file loading Glemax's optional face definitions.
 * Use the named Marginalia face when it exists, and otherwise fall back to a
 * built-in face that is registered before any init file is evaluated. */
static int completion_face_id_or(const char *name, int fallback_id) {
  int face_id = face_id_from_name(name);
  return face_id >= 0 ? face_id : fallback_id;
}

static char *variable_completion_description(const char *name,
                                             VariableCompletionStyle *style) {
  memset(style, 0, sizeof(*style));
  style->path_face = -1;
  style->type_face =
      completion_face_id_or("marginalia-type", FACE_FONT_LOCK_TYPE);
  style->value_face =
      completion_face_id_or("marginalia-value", FACE_FONT_LOCK_VARIABLE_USE);
  style->documentation_face =
      completion_face_id_or("marginalia-documentation", FACE_FONT_LOCK_DOC);

  struct timespec profile_start = {0};
  if (vertico_profile_active)
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  Lisp symbol = lisp_from_locale_symbol(name);
  if (vertico_profile_active) {
    vertico_symbol_profile_ms += vertico_profile_elapsed_ms(profile_start);
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  }
  Lisp value = LISP_NIL;
  bool image_bound =
      glemax_monad_image_binding_value(lisp_monad_image(), name, &value);
  bool value_bound = image_bound;
  double image_lookup_ms =
      vertico_profile_active ? vertico_profile_elapsed_ms(profile_start) : 0.0;
  if (vertico_profile_active)
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  double dynamic_lookup_ms = 0.0;
  if (!value_bound) {
    value = lisp_symbol_value(symbol, &value_bound);
    if (vertico_profile_active)
      dynamic_lookup_ms = vertico_profile_elapsed_ms(profile_start);
  }
  if (vertico_profile_active)
    fprintf(stderr,
            "vertico-variable candidate=%s image-bound=%d image_ms=%.3f "
            "dynamic_ms=%.3f\n",
            name, image_bound, image_lookup_ms, dynamic_lookup_ms);
  if (!value_bound) {
    lisp_drop(&value);
    value = LISP_NIL;
  }
  if (vertico_profile_active) {
    vertico_binding_read_profile_ms +=
        vertico_profile_elapsed_ms(profile_start);
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  }
  bool is_local =
      current_buffer && local_variable_if_set_p(symbol, current_buffer);
  if (is_local || (!value_bound && current_buffer)) {
    lisp_drop(&value);
    value = buffer_local_value(symbol, current_buffer);
  }
  if (vertico_profile_active)
    vertico_buffer_value_profile_ms +=
        vertico_profile_elapsed_ms(profile_start);
  if (vertico_profile_active) {
    vertico_variable_lookup_profile_ms = vertico_symbol_profile_ms +
                                         vertico_binding_read_profile_ms +
                                         vertico_buffer_value_profile_ms;
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  }

  char *value_text = scheme_value_description(value);
  if (!value_text)
    value_text = strdup("nil");
  truncate_completion_text(&value_text, 42);
  if (vertico_profile_active) {
    vertico_value_format_profile_ms +=
        vertico_profile_elapsed_ms(profile_start);
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  }

  static Lisp documentation_symbol;
  lisp_cached_symbol(&documentation_symbol, "documentation");
  Lisp doc = lisp_object_property(symbol, documentation_symbol);
  char *doc_text =
      lisp_is_string(doc) ? lisp_to_locale_string(doc) : strdup("");
  if (!doc_text)
    doc_text = strdup("");
  for (char *p = doc_text; *p; p++)
    if (*p == '\n' || *p == '\r')
      *p = ' ';
  truncate_completion_text(&doc_text, 96);
  if (vertico_profile_active) {
    vertico_documentation_profile_ms +=
        vertico_profile_elapsed_ms(profile_start);
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  }

  const char *kind = is_local ? "lv" : "v";
  style->type_chars = strlen(kind);
  style->value_start = 9;
  style->value_chars = completion_char_count(value_text, strlen(value_text));
  style->value_face =
      lisp_is_false(value)
          ? completion_face_id_or("marginalia-null", FACE_FONT_LOCK_COMMENT)
      : lisp_is_string(value)
          ? completion_face_id_or("marginalia-string", FACE_FONT_LOCK_STRING)
      : lisp_is_number(value)
          ? completion_face_id_or("marginalia-number", FACE_FONT_LOCK_NUMBER)
          : completion_face_id_or("marginalia-value",
                                  FACE_FONT_LOCK_VARIABLE_USE);

  size_t length = strlen(kind) + 7 + 43 + 2 + strlen(doc_text) + 1;
  char *result = malloc(length);
  if (result) {
    snprintf(result, length, "%-2s       %-43s  %s", kind, value_text,
             doc_text);
    // %-2s plus seven separating spaces puts the value at character 9;
    // the fixed-width value field and two spaces put documentation at 54.
    style->documentation_start = 54;
    style->documentation_chars =
        completion_char_count(doc_text, strlen(doc_text));
  }
  free(value_text);
  free(doc_text);
  lisp_drop(&doc);
  lisp_drop(&value);
  lisp_drop(&symbol);
  return result;
}

static size_t completion_char_count(const char *text, size_t byte_length) {
  size_t chars = 0;
  for (size_t i = 0; i < byte_length;) {
    size_t width = utf8_char_len((uint8_t)text[i]);
    if (width == 0 || width > byte_length - i)
      width = 1;
    i += width;
    chars++;
  }
  return chars;
}

static void truncate_completion_text(char **text, size_t max_chars) {
  if (!text || !*text || max_chars == 0)
    return;
  size_t byte_length = strlen(*text);
  if (completion_char_count(*text, byte_length) <= max_chars)
    return;

  size_t tail_start = byte_length;
  size_t tail_chars = max_chars - 1;
  while (tail_start > 0 && tail_chars > 0) {
    tail_start--;
    if (((unsigned char)(*text)[tail_start] & 0xc0) != 0x80)
      tail_chars--;
  }

  const char ellipsis[] = "\xe2\x80\xa6";
  size_t tail_length = byte_length - tail_start;
  size_t result_length = sizeof(ellipsis) - 1 + tail_length;
  if (result_length > byte_length) {
    char *resized = realloc(*text, result_length + 1);
    if (!resized)
      return;
    *text = resized;
  }
  memmove(*text + sizeof(ellipsis) - 1, *text + tail_start, tail_length + 1);
  memcpy(*text, ellipsis, sizeof(ellipsis) - 1);
}

static void truncate_completion_text_end(char **text, size_t max_chars) {
  if (!text || !*text || max_chars == 0)
    return;
  size_t byte_length = strlen(*text);
  if (completion_char_count(*text, byte_length) <= max_chars)
    return;

  size_t prefix_end = 0;
  size_t prefix_chars = max_chars - 1;
  while (prefix_end < byte_length && prefix_chars > 0) {
    size_t width = utf8_char_len((uint8_t)(*text)[prefix_end]);
    if (width == 0 || width > byte_length - prefix_end)
      width = 1;
    prefix_end += width;
    prefix_chars--;
  }

  const char ellipsis[] = "\xe2\x80\xa6";
  size_t result_length = prefix_end + sizeof(ellipsis) - 1;
  char *result = realloc(*text, result_length + 1);
  if (!result)
    return;
  *text = result;
  memcpy(*text + prefix_end, ellipsis, sizeof(ellipsis) - 1);
  (*text)[result_length] = '\0';
}

static char *function_completion_description(const char *name,
                                             FunctionCompletionStyle *style) {
  memset(style, 0, sizeof(*style));
  style->type_face =
      completion_face_id_or("marginalia-type", FACE_FONT_LOCK_TYPE);
  style->documentation_face =
      completion_face_id_or("marginalia-documentation", FACE_FONT_LOCK_DOC);

  GlemaxMonadDefinitionInfo info = {0};
  (void)glemax_monad_image_definition_info(lisp_monad_image(), name, &info);
  char *type = strdup(info.type_signature[0] ? info.type_signature : "? -> ?");
  if (!type)
    return NULL;
  for (char *p = type; *p; p++)
    if (*p == '\n' || *p == '\r')
      *p = ' ';
  if (!strstr(type, "->")) {
    char *result_type = NULL;
    if (asprintf(&result_type, "() -> %s", type) < 0)
      result_type = NULL;
    free(type);
    type = result_type;
    if (!type)
      return NULL;
  }

  const char *image_doc =
      glemax_monad_image_documentation(lisp_monad_image(), name);
  char *documentation = image_doc && *image_doc ? strdup(image_doc) : NULL;
  if (!documentation && lisp_definition_is_function_name(name)) {
    bool bound = false;
    Lisp procedure = lisp_lookup(name, &bound);
    if (bound && lisp_is_true(lisp_procedure_p(procedure))) {
      static Lisp documentation_property;
      if (!documentation_property)
        documentation_property = lisp_from_locale_symbol("documentation");
      Lisp doc = lisp_procedure_property(procedure, documentation_property);
      if (lisp_is_string(doc))
        documentation = lisp_to_locale_string(doc);
      lisp_drop(&doc);
    }
    lisp_drop(&procedure);
  }
  if (!documentation)
    documentation = strdup("Not documented.");
  if (!documentation) {
    free(type);
    return NULL;
  }
  for (char *p = documentation; *p; p++)
    if (*p == '\n' || *p == '\r')
      *p = ' ';
  if (strlen(documentation) > 96) {
    documentation[93] = '.';
    documentation[94] = '.';
    documentation[95] = '.';
    documentation[96] = '\0';
  }

  const size_t type_width = 56;
  style->type_chars = completion_char_count(type, strlen(type));
  if (style->type_chars > type_width)
    style->type_chars = type_width;
  style->documentation_start = type_width + 2;
  style->documentation_chars =
      completion_char_count(documentation, strlen(documentation));
  size_t length = type_width + 2 + strlen(documentation) + 1;
  char *description = malloc(length);
  if (description) {
    snprintf(description, length, "%-*.*s  %s", (int)type_width,
             (int)type_width, type, documentation);
  }
  free(type);
  free(documentation);
  return description;
}

static const char *completion_value_type(Lisp value) {
  if (lisp_is_false(value))
    return "Nil";
  if (lisp_is_string(value))
    return "String";
  if (lisp_is_integer(value))
    return "Int";
  if (lisp_is_number(value))
    return "Number";
  if (lisp_is_procedure(value))
    return "Function";
  if (lisp_is_pair(value))
    return "List";
  if (lisp_is_symbol(value))
    return "Symbol";
  return "Value";
}

static char *expression_completion_description(const char *name,
                                               FunctionCompletionStyle *style) {
  GlemaxMonadDefinitionInfo info = {0};
  bool has_image_definition =
      glemax_monad_image_definition_info(lisp_monad_image(), name, &info) &&
      info.type_signature[0] != '\0';
  if (lisp_definition_is_function_name(name) || has_image_definition)
    return function_completion_description(name, style);

  memset(style, 0, sizeof(*style));
  style->type_face =
      completion_face_id_or("marginalia-type", FACE_FONT_LOCK_TYPE);
  style->documentation_face =
      completion_face_id_or("marginalia-documentation", FACE_FONT_LOCK_DOC);

  Lisp symbol = lisp_from_locale_symbol(name);
  Lisp module_var = lisp_module_variable(lisp_current_module(), symbol);
  Lisp value = LISP_NIL;
  if (lisp_is_true(module_var) &&
      lisp_is_true(lisp_variable_bound_p(module_var)))
    value = lisp_variable_ref(module_var);
  else if (current_buffer)
    value = buffer_local_value(symbol, current_buffer);

  if (lisp_is_procedure(value)) {
    lisp_drop(&value);
    lisp_drop(&module_var);
    lisp_drop(&symbol);
    return function_completion_description(name, style);
  }

  const char *type = completion_value_type(value);
  char *documentation = NULL;
  Lisp doc =
      lisp_object_property(symbol, lisp_from_locale_symbol("documentation"));
  if (lisp_is_string(doc))
    documentation = lisp_to_locale_string(doc);
  if (!documentation)
    documentation = strdup("");
  for (char *p = documentation; *p; p++)
    if (*p == '\n' || *p == '\r')
      *p = ' ';
  if (strlen(documentation) > 96) {
    documentation[93] = '.';
    documentation[94] = '.';
    documentation[95] = '.';
    documentation[96] = '\0';
  }

  style->type_chars = strlen(type);
  style->documentation_start = 58;
  style->documentation_chars =
      completion_char_count(documentation, strlen(documentation));
  size_t length = 56 + 2 + strlen(documentation) + 1;
  char *description = malloc(length);
  if (description)
    snprintf(description, length, "%-56s  %s", type, documentation);
  free(documentation);
  lisp_drop(&doc);
  lisp_drop(&value);
  lisp_drop(&module_var);
  lisp_drop(&symbol);
  return description;
}

static char *library_completion_path(const char *name) {
  const char *loaded_path = lisp_loaded_module_source(name);
  if (loaded_path)
    return strdup(loaded_path);

  Lisp source_path_symbol = lisp_from_locale_symbol("find-library-source-path");
  bool source_path_found = false;
  Lisp directories = lisp_symbol_value(source_path_symbol, &source_path_found);
  if (!source_path_found || lisp_is_false(directories)) {
    lisp_drop(&directories);
    Lisp load_path_symbol = lisp_from_locale_symbol("load-path");
    directories = lisp_symbol_value(load_path_symbol, NULL);
    lisp_drop(&load_path_symbol);
  }
  lisp_drop(&source_path_symbol);

  char *path = NULL;
  size_t name_length = strlen(name);
  char *filename = malloc(name_length + sizeof(".mon"));
  if (!filename)
    goto done;
  memcpy(filename, name, name_length);
  memcpy(filename + name_length, ".mon", sizeof(".mon"));

  const char *names[] = {name, filename};
  for (size_t name_index = 0;
       name_index < sizeof(names) / sizeof(names[0]) && !path; name_index++) {
    for (Lisp tail = directories; lisp_is_pair(tail); tail = lisp_cdr(tail)) {
      Lisp directory_value = lisp_car(tail);
      if (lisp_is_string(directory_value)) {
        char *directory = lisp_to_locale_string(directory_value);
        if (directory) {
          size_t length = strlen(directory) + strlen(names[name_index]) + 2;
          char *candidate = malloc(length);
          if (candidate) {
            snprintf(candidate, length, "%s/%s", directory, names[name_index]);
            struct stat st;
            if (stat(candidate, &st) == 0 && S_ISREG(st.st_mode))
              path = candidate;
            else
              free(candidate);
          }
          free(directory);
        }
      }
      lisp_drop(&directory_value);
      if (path)
        break;
    }
  }
  free(filename);
  lisp_drop(&directories);
  return path ? path : strdup("");

done:
  lisp_drop(&directories);
  return path ? path : strdup("");
}

static char *library_completion_summary(const char *path) {
  struct stat file_stat;
  if (!path || !*path || stat(path, &file_stat) != 0)
    return strdup("");

  for (size_t i = 0; i < LIBRARY_SUMMARY_CACHE_SIZE; i++) {
    LibrarySummaryCacheEntry *entry = &library_summary_cache[i];
    if (entry->path && entry->mtime == file_stat.st_mtime &&
        entry->size == file_stat.st_size && strcmp(entry->path, path) == 0)
      return strdup(entry->summary);
  }

  FILE *source = fopen(path, "r");
  if (!source)
    return strdup("");

  char line[1024];
  char *read = fgets(line, sizeof(line), source);
  fclose(source);
  if (!read)
    return strdup("");

  line[strcspn(line, "\r\n")] = '\0';
  char *summary = line;
  while (isspace((unsigned char)*summary))
    summary++;
  if (*summary != ';')
    return strdup("");
  while (*summary == ';' || isspace((unsigned char)*summary))
    summary++;

  char *separator = strstr(summary, " -");
  if (separator) {
    char *dash = separator + 1;
    while (*dash == '-')
      dash++;
    if (isspace((unsigned char)*dash)) {
      summary = dash + 1;
      while (isspace((unsigned char)*summary))
        summary++;
    }
  }

  char *mode_cookie = strstr(summary, " -*-");
  if (mode_cookie)
    *mode_cookie = '\0';
  size_t length = strlen(summary);
  while (length > 0 && isspace((unsigned char)summary[length - 1]))
    summary[--length] = '\0';

  char *result = strdup(summary);
  if (result) {
    truncate_completion_text_end(&result, 38);
    LibrarySummaryCacheEntry *entry =
        &library_summary_cache[library_summary_cache_next];
    library_summary_cache_next =
        (library_summary_cache_next + 1) % LIBRARY_SUMMARY_CACHE_SIZE;
    free(entry->path);
    free(entry->summary);
    entry->path = strdup(path);
    entry->summary = strdup(result);
    entry->mtime = file_stat.st_mtime;
    entry->size = file_stat.st_size;
    if (!entry->path || !entry->summary) {
      free(entry->path);
      free(entry->summary);
      memset(entry, 0, sizeof(*entry));
    }
  }
  return result;
}

static char *completion_annotation_row(const char *status,
                                       const char *description,
                                       const char *path) {
  size_t description_length = strlen(description);
  size_t description_field_bytes =
      description_length > 38 ? description_length : 38;
  size_t path_length = strlen(path);
  /* printf field widths count bytes; a 38-character UTF-8 description may
   * require more than 38 bytes before the path column. */
  size_t length = 8 + 2 + description_field_bytes + 2 + path_length + 1;
  char *row = malloc(length);
  if (row)
    snprintf(row, length, "%-8s  %-38s  %s", status, description, path);
  return row;
}

static char *library_completion_description(const char *name,
                                            VariableCompletionStyle *style) {
  memset(style, 0, sizeof(*style));
  bool loaded = lisp_loaded_module_source(name) != NULL;
  char *path = library_completion_path(name);
  if (!path)
    return NULL;
  char *summary = library_completion_summary(path);
  if (!summary) {
    free(path);
    return NULL;
  }
  truncate_completion_text(&path, 96);
  size_t path_length = strlen(path);
  size_t summary_length = strlen(summary);
  const char *status = loaded ? "Loaded" : "";
  style->type_face = loaded ? FACE_SUCCESS : face_id_from_name("shadow");
  style->value_face =
      completion_face_id_or("marginalia-documentation", FACE_FONT_LOCK_DOC);
  style->path_face =
      completion_face_id_or("marginalia-file-name", style->value_face);
  style->documentation_face =
      completion_face_id_or("marginalia-documentation", FACE_FONT_LOCK_DOC);
  style->type_chars = strlen(status);
  style->value_start = 10;
  style->value_chars = completion_char_count(summary, summary_length);
  style->documentation_start = 50;
  style->documentation_chars = completion_char_count(path, path_length);
  char *row = completion_annotation_row(status, summary, path);
  free(summary);
  free(path);
  return row;
}

static char *theme_completion_description(const char *name,
                                          VariableCompletionStyle *style) {
  memset(style, 0, sizeof(*style));
  Theme *theme = get_theme(name);
  Lisp symbol = lisp_from_locale_symbol(name);
  bool loaded = theme_cache &&
                lisp_is_true(lisp_member(symbol, theme_cache->enabled_themes));
  const char *status = loaded ? "Loaded" : "";
  char *path = theme_file(name);
  char *file_description = NULL;
  if (!theme && path)
    file_description = theme_file_description(path);
  const char *description = theme && theme->description ? theme->description
                            : file_description          ? file_description
                                                        : "Custom theme";
  if (!path)
    path = strdup("");
  if (!path) {
    lisp_drop(&symbol);
    return NULL;
  }
  truncate_completion_text(&path, 96);
  char *flat_description = strdup(description);
  free(file_description);
  if (!flat_description) {
    free(path);
    lisp_drop(&symbol);
    return NULL;
  }
  for (char *p = flat_description; *p; p++)
    if (*p == '\n' || *p == '\r')
      *p = ' ';
  truncate_completion_text_end(&flat_description, 38);

  style->type_face = loaded ? FACE_SUCCESS : face_id_from_name("shadow");
  style->value_face =
      completion_face_id_or("marginalia-documentation", FACE_FONT_LOCK_DOC);
  style->path_face =
      completion_face_id_or("marginalia-file-name", style->value_face);
  style->type_chars = strlen(status);
  style->value_start = 10;
  style->value_chars =
      completion_char_count(flat_description, strlen(flat_description));
  size_t path_chars = completion_char_count(path, strlen(path));
  style->documentation_start = 50;
  style->documentation_chars = path_chars;
  char *row = completion_annotation_row(status, flat_description, path);
  free(flat_description);
  free(path);
  lisp_drop(&symbol);
  return row;
}

/* Marginalia limits a field to half the window. */
static size_t annotation_field_width(void) {
  size_t half = (size_t)(selected_frame->wm.minibuffer_window->width /
                         selected_frame->column_width / 2);
  return half < 80 ? half : 80;
}

/* The first line of a command's documentation. */
static char *command_completion_description(const char *name,
                                            VariableCompletionStyle *style) {
  const char *text = glemax_monad_image_documentation(lisp_monad_image(), name);
  char *documentation = NULL;
  if (text && *text) {
    documentation = strndup(text, strcspn(text, "\n"));
  } else {
    bool bound = false;
    Lisp procedure = lisp_lookup(name, &bound);
    if (bound && lisp_is_procedure(procedure)) {
      static Lisp property;
      Lisp doc = lisp_procedure_property(
          procedure, lisp_cached_symbol(&property, "documentation"));
      documentation = lisp_is_string(doc) ? lisp_to_locale_string(doc) : NULL;
      if (documentation)
        documentation[strcspn(documentation, "\n")] = '\0';
      lisp_drop(&doc);
    }
    lisp_drop(&procedure);
  }
  if (!documentation)
    return strdup("");
  truncate_completion_text_end(&documentation, annotation_field_width());
  style->documentation_face = completion_face_id_or("marginalia-documentation",
                                                    FACE_COMPLETIONS_ANNOTATIONS);
  style->documentation_chars =
      completion_char_count(documentation, strlen(documentation));
  return documentation;
}

static void format_file_size(char *out, size_t capacity, off_t bytes) {
  static const char suffixes[] = " kMGTPE";
  double size = (double)bytes;
  size_t unit = 0;
  while (size >= 1024.0 && suffixes[unit + 1]) {
    size /= 1024.0;
    unit++;
  }
  if (!unit)
    snprintf(out, capacity, "%d", (int)size);
  else
    snprintf(out, capacity, size < 10.0 ? "%.1f%c" : "%.0f%c", size,
             suffixes[unit]);
}

/* Modification status, major mode and visited file. */
static char *buffer_completion_description(const char *name,
                                           VariableCompletionStyle *style) {
  Buffer *buffer = get_buffer(name);
  if (!buffer)
    return NULL;
  static Lisp variable;
  Lisp mode = buffer_local_value(lisp_cached_symbol(&variable, "major-mode"),
                                 buffer);
  char size[16];
  format_file_size(size, sizeof(size), (off_t)rope_byte_length(buffer->rope));
  char *file =
      buffer->filename ? abbreviate_home_path(buffer->filename) : strdup("");
  if (file)
    truncate_completion_text(&file, annotation_field_width() / 2);
  char *description = NULL;
  if (asprintf(&description, "%s%s %7s  %-20.20s  %s",
               buffer->modified ? "*" : " ", buffer->read_only ? "%" : " ",
               size, lisp_is_symbol(mode) ? lisp_symbol_name(mode) : "",
               file ? file : "") < 0)
    description = NULL;
  style->type_face =
      completion_face_id_or("marginalia-size", FACE_FONT_LOCK_NUMBER);
  style->type_chars = 10;
  style->value_face =
      completion_face_id_or("marginalia-mode", FACE_FONT_LOCK_KEYWORD);
  style->value_start = 12;
  style->value_chars = 20;
  style->documentation_face = completion_face_id_or(
      "marginalia-file-name", FACE_COMPLETIONS_ANNOTATIONS);
  style->documentation_start = 34;
  style->documentation_chars = file ? completion_char_count(file, strlen(file)) : 0;
  free(file);
  return description;
}

/* First key sequence that runs the command NAME, as in `where-is-internal'. */
static const char *command_key(const char *name) {
  KeyChordMap *saved = selected_frame->wm.previous_window
                           ? selected_frame->wm.previous_window->buffer->keymap
                           : NULL;
  KeyChordMap *maps[] = {saved, &keymap};
  for (size_t m = 0; m < sizeof(maps) / sizeof(maps[0]); m++)
    for (size_t i = 0; maps[m] && i < maps[m]->count; i++) {
      const KeyChordBinding *binding = &maps[m]->bindings[i];
      if (binding->command_name && strcmp(binding->command_name, name) == 0)
        return function_keys_decode(binding->notation);
    }
  return NULL;
}

static void display_completions(Lisp completions, const char *input) {
  (void)input;
  bool profile = getenv("GLEMAX_PROFILE_COMPLETION_RENDER") != NULL;
  struct timespec profile_start = {0}, profile_mark = {0}, profile_now = {0};
  double annotation_ms = 0.0, rows_ms = 0.0, line_count_ms = 0.0;
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  Buffer *completions_buf = get_buffer("*Completions*");
  if (!completions_buf) {
    completions_buf = buffer_create("*Completions*");
  }

  // Clear buffer
  size_t len = rope_char_length(completions_buf->rope);
  if (len > 0) {
    clear_text_properties(completions_buf);
    completions_buf->rope = rope_delete_chars(completions_buf->rope, 0, len);
  }

  size_t pos = 0;
  Lisp face_sym = lisp_from_locale_symbol("face");

  int shadow_face = face_id_from_name("shadow");
  int help_key_binding_face = face_id_from_name("help-key-binding");
  int common_part_face = face_id_from_name("completions-common-part");
  int first_diff_face = face_id_from_name("completions-first-difference");
  int highlight_face = face_id_from_name("completions-highlight");

  bool face_preview = completion_display == MINIBUFFER_COMPLETION_FACE_PREVIEW;
  bool show_variable_descriptions =
      completion_display == MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA;
  bool show_function_descriptions =
      completion_display == MINIBUFFER_COMPLETION_FUNCTION_MARGINALIA;
  bool show_expression_descriptions =
      completion_display == MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA;
  bool show_library_descriptions =
      completion_display == MINIBUFFER_COMPLETION_LIBRARY_MARGINALIA;
  bool show_theme_descriptions =
      completion_display == MINIBUFFER_COMPLETION_THEME_MARGINALIA;
  bool show_marginalia = show_variable_descriptions ||
                         show_function_descriptions ||
                         show_expression_descriptions ||
                         show_library_descriptions || show_theme_descriptions;
  bool show_help_text = !face_preview && !show_marginalia &&
                        lisp_get_bool("completion-show-help", true);

  // Show help text if enabled
  if (show_help_text) {
    const char *line1 = "Click or type ";
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, line1, strlen(line1));
    pos += strlen(line1);

    const char *key1 = "M-RET";
    size_t key1_start = pos;
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, key1, strlen(key1));
    put_text_property(completions_buf, key1_start, key1_start + strlen(key1),
                      face_sym, lisp_from_int(help_key_binding_face));
    pos += strlen(key1);

    const char *line2 = " on a completion to select it.\nType ";
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, line2, strlen(line2));
    pos += strlen(line2);

    const char *key2 = "M-<down>";
    size_t key2_start = pos;
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, key2, strlen(key2));
    put_text_property(completions_buf, key2_start, key2_start + strlen(key2),
                      face_sym, lisp_from_int(help_key_binding_face));
    pos += strlen(key2);

    const char *line3 = " or ";
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, line3, strlen(line3));
    pos += strlen(line3);

    const char *key3 = "M-<up>";
    size_t key3_start = pos;
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, key3, strlen(key3));
    put_text_property(completions_buf, key3_start, key3_start + strlen(key3),
                      face_sym, lisp_from_int(help_key_binding_face));
    pos += strlen(key3);

    const char *line4 = " to move point between completions.\n";
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, line4, strlen(line4));
    pos += strlen(line4);
  }

  // Count line
  int count = (int)lisp_length(completions);
  /* C-h v completion always carries its marginalia, including the initial
   * unfiltered candidate set.  Candidate collection is already indexed;
   * hiding the annotations for large sets made the broadest query the one
   * least useful to inspect. */
  char count_line[128];
  snprintf(count_line, sizeof(count_line), "%d possible completion%s:\n", count,
           count == 1 ? "" : "s");
  size_t count_line_start = pos;
  completions_buf->rope = rope_insert_chars(completions_buf->rope, pos,
                                            count_line, strlen(count_line));
  put_text_property(completions_buf, count_line_start,
                    count_line_start + strlen(count_line), face_sym,
                    lisp_from_int(shadow_face));
  pos += strlen(count_line);

  // Add blank line after count ONLY if help was shown
  if (show_help_text) {
    completions_buf->rope =
        rope_insert_chars(completions_buf->rope, pos, "\n", 1);
    pos += 1;
  }

  // Store where first completion starts
  size_t first_completion_start = pos;

  // Calculate common prefix
  size_t common_len = 0;
  Lisp tail = completions;
  char *first_completion = NULL;

  if (lisp_is_pair(tail)) {
    Lisp item = lisp_car(tail);
    if (lisp_is_symbol(item)) {
      item = lisp_symbol_to_string(item);
    }
    if (lisp_is_string(item)) {
      first_completion = lisp_to_locale_string(item);
      common_len = strlen(first_completion);
    }
    tail = lisp_cdr(tail);
  }

  if (first_completion) {
    while (lisp_is_pair(tail)) {
      Lisp item = lisp_car(tail);
      if (lisp_is_symbol(item)) {
        item = lisp_symbol_to_string(item);
      }
      if (lisp_is_string(item)) {
        char *str = lisp_to_locale_string(item);
        size_t prefix = common_prefix_length(first_completion, str);
        if (prefix < common_len) {
          common_len = prefix;
        }
        free(str);
      }
      tail = lisp_cdr(tail);
    }
    free(first_completion);
  }

  // Collect all completions and find max length
  typedef struct {
    char *str;
    size_t len;
    int face_id;
    char *description;
    VariableCompletionStyle variable_style;
    FunctionCompletionStyle function_style;
  } CompletionItem;

  CompletionItem *items = malloc(count * sizeof(CompletionItem));
  int item_idx = 0;
  size_t max_len = 0;

  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_mark);
  tail = completions;
  while (lisp_is_pair(tail)) {
    Lisp item = lisp_car(tail);
    if (lisp_is_symbol(item)) {
      item = lisp_symbol_to_string(item);
    }
    if (lisp_is_string(item)) {
      items[item_idx].str = lisp_to_locale_string(item);
      items[item_idx].len = strlen(items[item_idx].str);
      items[item_idx].face_id =
          face_preview ? face_id_from_name(items[item_idx].str) : -1;
      items[item_idx].description =
          face_preview ? face_completion_description(items[item_idx].str)
          : show_variable_descriptions
              ? variable_completion_description(items[item_idx].str,
                                                &items[item_idx].variable_style)
          : show_function_descriptions
              ? function_completion_description(items[item_idx].str,
                                                &items[item_idx].function_style)
          : show_expression_descriptions
              ? expression_completion_description(
                    items[item_idx].str, &items[item_idx].function_style)
          : show_library_descriptions
              ? library_completion_description(items[item_idx].str,
                                               &items[item_idx].variable_style)
          : show_theme_descriptions
              ? theme_completion_description(items[item_idx].str,
                                             &items[item_idx].variable_style)
              : NULL;
      if (face_preview && !items[item_idx].description)
        items[item_idx].description = strdup("Face description unavailable.");
      if (items[item_idx].len > max_len) {
        max_len = items[item_idx].len;
      }
      item_idx++;
    }
    tail = lisp_cdr(tail);
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    annotation_ms =
        (double)(profile_now.tv_sec - profile_mark.tv_sec) * 1000.0 +
        (double)(profile_now.tv_nsec - profile_mark.tv_nsec) / 1000000.0;
    profile_mark = profile_now;
  }

  // Calculate columns
  Window *ref_window = selected_frame->wm.selected;
  int window_width = ref_window->width / selected_frame->column_width;
  if (window_width < 40)
    window_width = 80;

  int tab_width = 8;
  int column_width = max_len + tab_width;
  int num_columns =
      (face_preview || show_marginalia) ? 1 : window_width / column_width;
  if (num_columns < 1)
    num_columns = 1;
  if (num_columns > count)
    num_columns = count;

  // Cache
  last_completion_column_count = num_columns;
  last_completion_count = count;
  last_completion_max_len = max_len;

  // Insert completions
  size_t first_completion_end = 0;
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_mark);
  for (int i = 0; i < item_idx; i++) {
    size_t start_pos = pos;

    // Insert completion text
    completions_buf->rope = rope_insert_chars(completions_buf->rope, pos,
                                              items[i].str, items[i].len);

    // Track first completion end
    if (i == 0) {
      first_completion_end = pos + items[i].len;
    }

    if (!face_preview) {
      // Apply faces for common part and first difference
      if (common_len > 0 && common_len <= items[i].len) {
        put_text_property(completions_buf, start_pos, start_pos + common_len,
                          face_sym, lisp_from_int(common_part_face));
      }

      if (common_len > 0 && common_len < items[i].len) {
        put_text_property(completions_buf, start_pos + common_len,
                          start_pos + common_len + 1, face_sym,
                          lisp_from_int(first_diff_face));
      }
    }

    pos += items[i].len;

    if (show_marginalia) {
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\t", 1);
      Lisp space_spec = lisp_list_3(
          lisp_from_utf8_symbol("space"), lisp_from_utf8_symbol(":align-to"),
          lisp_from_int((int)((max_len + 3) * selected_frame->column_width)));
      put_text_property(completions_buf, pos, pos + 1,
                        lisp_from_utf8_symbol("display"), space_spec);
      pos++;

      size_t description_start = pos;
      size_t description_length = strlen(items[i].description);
      size_t description_chars =
          completion_char_count(items[i].description, description_length);
      completions_buf->rope = rope_insert_chars(
          completions_buf->rope, pos, items[i].description, description_length);
      put_text_property(completions_buf, description_start,
                        description_start + description_chars, face_sym,
                        lisp_from_int(shadow_face));
      if (show_variable_descriptions || show_library_descriptions ||
          show_theme_descriptions) {
        VariableCompletionStyle *style = &items[i].variable_style;
        if (style->type_face >= 0 && style->type_chars > 0)
          put_text_property(completions_buf, description_start,
                            description_start + style->type_chars, face_sym,
                            lisp_from_int(style->type_face));
        if (style->value_face >= 0 && style->value_chars > 0)
          put_text_property(
              completions_buf, description_start + style->value_start,
              description_start + style->value_start + style->value_chars,
              face_sym, lisp_from_int(style->value_face));
        if (style->documentation_face >= 0 && style->documentation_chars > 0)
          put_text_property(
              completions_buf, description_start + style->documentation_start,
              description_start + style->documentation_start +
                  style->documentation_chars,
              face_sym,
              lisp_from_int(style->path_face >= 0 ? style->path_face
                                                  : style->documentation_face));
      } else {
        FunctionCompletionStyle *style = &items[i].function_style;
        if (style->type_face >= 0 && style->type_chars > 0)
          put_text_property(completions_buf, description_start,
                            description_start + style->type_chars, face_sym,
                            lisp_from_int(style->type_face));
        if (style->documentation_face >= 0 && style->documentation_chars > 0)
          put_text_property(completions_buf,
                            description_start + style->documentation_start,
                            description_start + style->documentation_start +
                                style->documentation_chars,
                            face_sym, lisp_from_int(style->documentation_face));
      }
      pos += description_chars;
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\n", 1);
      pos++;
      continue;
    }

    if (face_preview) {
      /* Keep the face name as the only logical completion.  The two
       * tabs are physical separators whose display properties align a
       * rendered sample and its documentation in Emacs-style columns;
       * completion navigation treats the whole row as one candidate. */
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\t", 1);
      int sample_pixel = (int)((max_len + 3) * selected_frame->column_width);
      Lisp sample_space = lisp_list_3(lisp_from_utf8_symbol("space"),
                                      lisp_from_utf8_symbol(":align-to"),
                                      lisp_from_int(sample_pixel));
      put_text_property(completions_buf, pos, pos + 1,
                        lisp_from_utf8_symbol("display"), sample_space);
      pos++;

      const char *sample = "Cwm fjord bank glyphs vext quiz.";
      size_t sample_start = pos;
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, sample, strlen(sample));
      size_t sample_chars = completion_char_count(sample, strlen(sample));
      if (items[i].face_id >= 0)
        put_text_property(completions_buf, sample_start,
                          sample_start + sample_chars, face_sym,
                          lisp_from_int(items[i].face_id));
      pos += sample_chars;

      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\t", 1);
      int description_pixel =
          (int)((max_len + strlen(sample) + 6) * selected_frame->column_width);
      Lisp description_space = lisp_list_3(lisp_from_utf8_symbol("space"),
                                           lisp_from_utf8_symbol(":align-to"),
                                           lisp_from_int(description_pixel));
      put_text_property(completions_buf, pos, pos + 1,
                        lisp_from_utf8_symbol("display"), description_space);
      pos++;

      size_t description_start = pos;
      size_t description_length = strlen(items[i].description);
      size_t description_chars =
          completion_char_count(items[i].description, description_length);
      completions_buf->rope = rope_insert_chars(
          completions_buf->rope, pos, items[i].description, description_length);
      put_text_property(completions_buf, description_start,
                        description_start + description_chars, face_sym,
                        lisp_from_int(shadow_face));
      pos += description_chars;
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\n", 1);
      pos++;
      continue;
    }

    // Determine row position
    int col = i % num_columns;
    bool is_last_in_row = (col == num_columns - 1) || (i == item_idx - 1);

    if (is_last_in_row) {
      // End of row - newline
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\n", 1);
      pos += 1;
    } else {
      // Insert a tab with display property (space :align-to N)
      // to align to the start of the next column slot
      completions_buf->rope =
          rope_insert_chars(completions_buf->rope, pos, "\t", 1);

      int next_col_idx = (i % num_columns) + 1;
      int target_pixel =
          next_col_idx * column_width * (int)selected_frame->column_width;

      Lisp space_spec = lisp_list_3(lisp_from_utf8_symbol("space"),
                                    lisp_from_utf8_symbol(":align-to"),
                                    lisp_from_int(target_pixel));
      put_text_property(completions_buf, pos, pos + 1,
                        lisp_from_utf8_symbol("display"), space_spec);
      pos += 1;
    }
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    rows_ms = (double)(profile_now.tv_sec - profile_mark.tv_sec) * 1000.0 +
              (double)(profile_now.tv_nsec - profile_mark.tv_nsec) / 1000000.0;
  }

  // Cleanup
  for (int i = 0; i < item_idx; i++) {
    free(items[i].str);
    free(items[i].description);
  }
  free(items);

  // Highlight first completion.  Face-preview completions deliberately keep
  // the candidate's actual face so its colors/background remain visible.
  if (face_preview && first_completion_end > first_completion_start) {
    put_text_property(completions_buf, first_completion_start,
                      first_completion_end, face_sym,
                      lisp_from_int(highlight_face));
  } else if (first_completion_end > first_completion_start) {
    put_text_property(completions_buf, first_completion_start,
                      first_completion_end, face_sym,
                      lisp_from_int(highlight_face));
  }

  completions_buf->pt = first_completion_start;
  completions_buf->modified = false;
  completions_buf->read_only = true;
  /* This buffer is rebuilt by direct rope operations above instead of the
   * normal editing API.  Drop both indexes so completion navigation and
   * window visibility use the new text's line topology. */
  newline_cache_invalidate(completions_buf);
  wrap_cache_invalidate(completions_buf);

  // Display window

  Window *leaves[MAX_LEAF_WINDOWS];
  int window_count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  Window *existing = NULL;
  for (int i = 0; i < window_count; i++) {
    if (leaves[i]->buffer == completions_buf) {
      existing = leaves[i];
      break;
    }
  }

  // Count lines in the completed buffer to size the window
  int line_count = 0;
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_mark);
  {
    size_t buf_len = rope_char_length(completions_buf->rope);
    for (size_t i = 0; i < buf_len; i++) {
      char c;
      rope_copy_chars(completions_buf->rope, i, 1, &c, 1);
      if (c == '\n')
        line_count++;
    }
    // Count final line if no trailing newline
    if (buf_len > 0) {
      char last;
      rope_copy_chars(completions_buf->rope, buf_len - 1, 1, &last, 1);
      if (last != '\n')
        line_count++;
    }
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    line_count_ms =
        (double)(profile_now.tv_sec - profile_mark.tv_sec) * 1000.0 +
        (double)(profile_now.tv_nsec - profile_mark.tv_nsec) / 1000000.0;
    fprintf(stderr,
            "completion render: candidates=%d annotations=%.3f ms "
            "row-insert=%.3f ms line-count=%.3f ms total=%.3f ms\n",
            item_idx, annotation_ms, rows_ms, line_count_ms,
            (double)(profile_now.tv_sec - profile_start.tv_sec) * 1000.0 +
                (double)(profile_now.tv_nsec - profile_start.tv_nsec) /
                    1000000.0);
  }

  // At least 3 lines, no upper cap — let the window be as tall as the content
  // NOTE The ? 3 is not really needed
  int desired_lines = line_count < 3 ? 3 : line_count;

  if (!existing) {
    Window *bottom = split_root_window_below(-desired_lines);
    if (bottom) {
      bottom->buffer = completions_buf;
      bottom->point = first_completion_start;
      bottom->scrollx = 0;
      bottom->scrolly = 0;
      bottom->scroll_cursor_valid = false;
    }
  } else {
    existing->point = first_completion_start;
    existing->scrollx = 0;
    existing->scrolly = 0;
    existing->scroll_cursor_valid = false;
    fit_window_to_buffer(existing);
  }
}

static void close_completion_window() {
  Buffer *completions_buf = get_buffer("*Completions*");
  if (!completions_buf)
    return;

  Window *leaves[MAX_LEAF_WINDOWS];
  int window_count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  Window *completions_win = NULL;
  for (int i = 0; i < window_count; i++) {
    if (leaves[i]->buffer == completions_buf) {
      completions_win = leaves[i];
      break;
    }
  }
  if (!completions_win)
    return;

  Window *mb_win = selected_frame->wm.minibuffer_window;
  size_t mb_pt = mb_win->point;

  // The completions window is always the right/bottom child of root
  // (created by split_root_window_below). Its sibling is top_wrapper
  // which contains all the real windows. Promote it back to root.
  Window *parent = completions_win->parent;
  if (!parent)
    return;

  Window *sibling =
      (parent->left == completions_win) ? parent->right : parent->left;
  if (!sibling)
    return;

  // Promote sibling to take parent's place
  sibling->parent = parent->parent;
  if (parent->parent) {
    if (parent->parent->left == parent)
      parent->parent->left = sibling;
    else
      parent->parent->right = sibling;
  } else {
    selected_frame->wm.root = sibling;
  }

  sibling->x = parent->x;
  sibling->y = parent->y;
  sibling->width = parent->width;
  sibling->height = parent->height;

  completions_win->parent = NULL;
  window_destroy(completions_win);
  parent->left = NULL;
  parent->right = NULL;
  window_destroy(parent);
  selected_frame->wm.window_count--;

  // Restore minibuffer as selected — do NOT touch current_buffer's pt
  // via set_buffer, just wire everything up directly
  selected_frame->wm.selected->is_selected = false;
  selected_frame->wm.selected = mb_win;
  mb_win->is_selected = true;
  current_buffer = mb_win->buffer;
  current_buffer->pt = mb_pt;
  mb_win->point = mb_pt;

  wm_recalculate_layout();
}

void minibuffer_complete() {
  if (!selected_frame->wm.minibuffer_active)
    return;

  if (vertico_active()) {
    char *input = vertico_insertion();
    if (input) {
      vertico_clear();
      insert_completion_into_minibuffer(input);
      free(input);
    }
    return;
  }

  if (lisp_is_false(completion_collection)) {
    message("No completion collection set");
    return;
  }

  bool repeated = lisp_is_proc_named(last_command, "minibuffer-complete");

  if (repeated && frame_resized_since_last_complete &&
      last_completion_max_len > 0) {
    Buffer *completions_buf = get_buffer("*Completions*");
    Window *completions_win =
        completions_buf ? get_buffer_window(completions_buf) : NULL;
    if (completions_win) {
      int window_width = completions_win->width / selected_frame->column_width;
      if (window_width < 40)
        window_width = 80;
      int new_columns = window_width / ((int)last_completion_max_len + 8);
      if (new_columns < 1)
        new_columns = 1;
      if (new_columns > last_completion_count)
        new_columns = last_completion_count;
      repeated = (new_columns == last_completion_column_count);
    }
  }
  frame_resized_since_last_complete = false;

  if (repeated) {
    Buffer *completions_buf = get_buffer("*Completions*");
    Window *completions_win =
        completions_buf ? get_buffer_window(completions_buf) : NULL;

    if (completions_win) {
      Window *saved_selected = selected_frame->wm.selected;
      Buffer *saved_buffer = current_buffer;
      size_t saved_pt = saved_buffer->pt;

      selected_frame->wm.selected = completions_win;
      current_buffer = completions_buf;
      current_buffer->pt = completions_win->point;

      Font *font = get_face_font(get_face(FACE_DEFAULT));
      float line_height = font->ascent + font->descent;
      float usable_height = completions_win->height - line_height;
      float scroll_bottom = completions_win->scrolly + usable_height;

      size_t total_lines = 0;
      rope_iter_t iter;
      rope_iter_init(&iter, completions_buf->rope, 0);
      uint32_t ch;
      while (rope_iter_next_char(&iter, &ch)) {
        if (ch == '\n')
          total_lines++;
      }
      rope_iter_destroy(&iter);
      float last_line_y = total_lines * line_height;

      if (scroll_bottom >= last_line_y) {
        completions_win->scrolly = 0;
        completions_win->point = 0;
        current_buffer->pt = 0;
      } else {
        scroll_up_command();
        completions_win->point = current_buffer->pt;
      }

      selected_frame->wm.selected = saved_selected;
      current_buffer = saved_buffer;
      current_buffer->pt = saved_pt;
      return;
    }
    // Window gone — fall through to re-show completions
  }

  char *input = get_minibuffer_contents();
  if (!input)
    input = strdup("");

  Lisp all_matches = all_completions_internal(input, completion_collection);

  int match_count = (int)lisp_length(all_matches);

  if (match_count == 0) {
    message("No match");
    lisp_drop(&all_matches);
    free(input);
    return;
  }

  // Helper: replace minibuffer input (after prompt) with completion string
  // For file completion the procedure returns the full path from
  // try_completion, so we always replace the entire input, not just the last
  // component.
#define REPLACE_MINIBUFFER_INPUT(comp_str)                                     \
  do {                                                                         \
    close_completion_window();                                                 \
    Buffer *mb = selected_frame->wm.minibuffer_window->buffer;                 \
    Lisp field_sym = lisp_from_locale_symbol("field");                         \
    size_t total_len = rope_char_length(mb->rope);                             \
    size_t prompt_end = 0;                                                     \
    for (size_t i = 0; i < total_len; i++) {                                   \
      Lisp field = get_text_property(mb, i, field_sym);                        \
      if (lisp_is_true(field)) {                                               \
        prompt_end = i + 1;                                                    \
      } else {                                                                 \
        break;                                                                 \
      }                                                                        \
    }                                                                          \
    size_t old_len = total_len - prompt_end;                                   \
    if (old_len > 0) {                                                         \
      remove_text_properties(mb, prompt_end, total_len);                       \
      mb->rope = rope_delete_chars(mb->rope, prompt_end, old_len);             \
    }                                                                          \
    size_t comp_len = strlen(comp_str);                                        \
    mb->rope = rope_insert_chars(mb->rope, prompt_end, comp_str, comp_len);    \
    mb->pt = prompt_end + comp_len;                                            \
    selected_frame->wm.minibuffer_window->point = mb->pt;                      \
  } while (0)

  if (match_count == 1) {
    Lisp match = lisp_car_borrowed(all_matches);
    char *completion = lisp_to_locale_string(match);

    // For procedure collections, try_completion returns the full path.
    // Use that instead of the bare all-completions entry.
    if (lisp_is_true(lisp_procedure_p(completion_collection))) {
      Lisp full = try_completion_internal(input, completion_collection);
      if (lisp_is_string(full)) {
        free(completion);
        completion = lisp_to_locale_string(full);
      }
      lisp_drop(&full);
    }

    if (strcasecmp(input, completion) == 0) {
      message("Sole completion");
      lisp_drop(&all_matches);
      free(completion);
      free(input);
      return;
    }

    REPLACE_MINIBUFFER_INPUT(completion);
    lisp_drop(&all_matches);
    free(completion);
    free(input);
    return;
  }

  // Multiple matches — get longest common prefix via try_completion
  Lisp result = try_completion_internal(input, completion_collection);

  if (lisp_is_false(result)) {
    message("No match");
    lisp_drop(&result);
    lisp_drop(&all_matches);
    free(input);
    return;
  }

  // try_completion returns #t when input is already an exact match
  if (lisp_is_true(result) && !lisp_is_string(result)) {
    display_completions(all_matches, input);
    lisp_drop(&result);
    lisp_drop(&all_matches);
    free(input);
    return;
  }

  char *completion = lisp_to_locale_string(result);

  if (strcasecmp(input, completion) != 0) {
    REPLACE_MINIBUFFER_INPUT(completion);
  } else {
    bool is_valid = is_exact_completion(input, completion_collection);
    if (is_valid)
      message("Complete, but not unique");
    display_completions(all_matches, input);
  }

#undef REPLACE_MINIBUFFER_INPUT

  lisp_drop(&result);
  lisp_drop(&all_matches);
  free(completion);
  free(input);
}

/* Submit INPUT, which is taken over, if the reader accepts it. */
static void minibuffer_submit(char *input) {
  if (!input)
    input = strdup("");
  const MinibufferCompletion *completion = minibuffer_completion();
  /* Empty input lets the caller apply its default. */
  if (*input && lisp_is_true(completion->collection) &&
      completion->requires_match && !minibuffer_completion_test(input)) {
    message("Match required");
    free(input);
    return;
  }
  free(minibuffer_result);
  minibuffer_result = input;
  minibuffer_exit_requested = true;
  minibuffer_abort_requested = false;
}

void minibuffer_complete_and_exit() {
  if (!selected_frame->wm.minibuffer_active)
    return;
  char *candidate = vertico_active() ? vertico_candidate() : NULL;
  minibuffer_submit(candidate ? candidate : get_minibuffer_contents());
}

static void minibuffer_exit_input(void) {
  if (selected_frame->wm.minibuffer_active)
    minibuffer_submit(get_minibuffer_contents());
}

/* In batch mode, only a keyboard macro can type into the minibuffer. */
static bool no_keys(void) { return batch_mode && !kmacro_executing(); }

static char *batch_read_from_stdin(const char *prompt,
                                   const char *initial_contents, Lisp hist);

char *read_from_minibuffer_with_completion(const char *prompt,
                                           const char *initial_contents,
                                           Lisp collection, Lisp predicate,
                                           Lisp hist) {
  return read_from_minibuffer_with_completion_display(
      prompt, initial_contents, collection, predicate, hist,
      MINIBUFFER_COMPLETION_STANDARD);
}

char *read_from_minibuffer_with_completion_display(
    const char *prompt, const char *initial_contents, Lisp collection,
    Lisp predicate, Lisp hist, MinibufferCompletionDisplay display) {
  // Set completion state
  completion_collection = collection;
  completion_predicate = predicate;
  MinibufferCompletionDisplay previous_display = completion_display;
  completion_display = display;
  completion_history = hist;
  static LispBindingCache table_binding, predicate_binding;
  Lisp outer_table = lisp_lookup("minibuffer-completion-table", NULL),
       outer_predicate = lisp_lookup("minibuffer-completion-predicate", NULL);
  lisp_c_define_cached(&table_binding, "minibuffer-completion-table",
                       lisp_own(collection));
  lisp_c_define_cached(&predicate_binding, "minibuffer-completion-predicate",
                       lisp_own(predicate));

  // Read from minibuffer with history
  char *result =
      no_keys()
          ? batch_read_from_stdin(prompt, initial_contents, hist)
          : read_from_minibuffer_internal(prompt, initial_contents, hist);

  // Clear completion state
  completion_collection = LISP_NIL;
  completion_predicate = LISP_NIL;
  completion_history = NULL;
  completion_display = previous_display;
  lisp_c_define_cached(&table_binding, "minibuffer-completion-table",
                       outer_table ? outer_table : lisp_own(LISP_NIL));
  lisp_c_define_cached(&predicate_binding, "minibuffer-completion-predicate",
                       outer_predicate ? outer_predicate : lisp_own(LISP_NIL));

  return result;
}

// Recursive edit - runs event loop until minibuffer exits
void recursive_edit(void) {
  minibuffer_exit_requested = false; // reset at entry, not just exit
  while (!minibuffer_exit_requested && !should_quit && live_frame_count() > 0) {
    if (kmacro_feed())
      continue;
    if (batch_mode)
      break;
    if (!event_loop_step())
      break;
  }
  minibuffer_exit_requested = false;
}

void exit_recursive_edit(void) { minibuffer_exit_requested = true; }

// Batch mode has no minibuffer UI.  Emacs echoes the prompt to stdout and
// reads one line from stdin; EOF on stdin signals end-of-file, exactly as
// Emacs --batch does.  Same history bookkeeping as the interactive path.
static char *batch_read_from_stdin(const char *prompt,
                                   const char *initial_contents, Lisp hist) {
  (void)initial_contents; // no editing UI to prefill

  Lisp history_symbol;
  bool record_history = true;
  if (LISP_UNBOUND_P(hist) || lisp_is_false(hist)) {
    history_symbol = lisp_from_locale_symbol("minibuffer-history");
  } else if (lisp_is_eq(hist, LISP_T)) {
    history_symbol = lisp_from_locale_symbol("minibuffer-history-no-record");
    record_history = false;
  } else if (lisp_is_symbol(hist)) {
    history_symbol = hist;
  } else {
    history_symbol = lisp_from_locale_symbol("minibuffer-history");
  }
  get_history_variable(history_symbol);

  if (prompt && *prompt) {
    fputs(prompt, stdout);
    fflush(stdout);
  }

  char *line = NULL;
  size_t cap = 0;
  ssize_t n = getline(&line, &cap, stdin);
  if (n < 0) {
    free(line);
    lisp_error(lisp_from_utf8_symbol("end-of-file"), "read-from-minibuffer",
               "Error reading from stdin", LISP_NIL, LISP_NIL);
  }
  if (n > 0 && line[n - 1] == '\n')
    line[--n] = '\0';
  if (n > 0 && line[n - 1] == '\r')
    line[--n] = '\0';

  if (record_history && *line)
    add_to_history(history_symbol, line);
  return line;
}

char *read_from_minibuffer_internal(const char *prompt,
                                    const char *initial_contents, Lisp hist) {
  if (no_keys())
    return batch_read_from_stdin(prompt, initial_contents, hist);

  Lisp history_symbol;
  bool record_history = true;

  if (LISP_UNBOUND_P(hist) || lisp_is_false(hist)) {
    history_symbol = lisp_from_locale_symbol("minibuffer-history");
  } else if (lisp_is_eq(hist, LISP_T)) {
    history_symbol = lisp_from_locale_symbol("minibuffer-history-no-record");
    record_history = false;
  } else if (lisp_is_symbol(hist)) {
    history_symbol = hist;
  } else {
    history_symbol = lisp_from_locale_symbol("minibuffer-history");
  }

  get_history_variable(history_symbol);
  active_history_state = get_or_create_history_state(history_symbol);
  set_history_position(history_symbol, -1);
  clear_original_input(history_symbol);

  minibuffer_exit_requested = false;
  minibuffer_abort_requested = false;
  if (minibuffer_result) {
    free(minibuffer_result);
    minibuffer_result = NULL;
  }

  activate_minibuffer();
  selected_frame->wm.minibuffer_message_start = 0;

  Buffer *mb = selected_frame->wm.minibuffer_window->buffer;
  size_t pos = 0;

  if (prompt) {
    size_t len = strlen(prompt);
    mb->rope = rope_insert_chars(mb->rope, pos, prompt, len);
    put_text_property(mb, pos, len, lisp_from_locale_symbol("read-only"),
                      LISP_T);
    int msg_face = face_id_from_name("minibuffer-prompt");
    put_text_property(mb, pos, len, lisp_from_locale_symbol("face"),
                      lisp_from_int(msg_face));
    put_text_property(mb, pos, len, lisp_from_locale_symbol("field"), LISP_T);
    pos += len;
  }

  if (initial_contents && *initial_contents) {
    size_t len = strlen(initial_contents);
    mb->rope = rope_insert_chars(mb->rope, pos, initial_contents, len);
    pos += len;
  }

  mb->pt = pos;
  selected_frame->wm.minibuffer_window->point = mb->pt;

  run_hook("minibuffer-setup-hook");
  recursive_edit();

  deactivate_minibuffer();

  char *result;
  if (minibuffer_abort_requested) {
    // C-g — return NULL so callers can distinguish abort from empty RET
    result = NULL;
  } else {
    result = minibuffer_result ? minibuffer_result : strdup("");
    if (result && *result && record_history) {
      add_to_history(history_symbol, result);
    }
  }

  minibuffer_result = NULL;
  minibuffer_exit_requested = false;
  minibuffer_abort_requested = false;
  active_history_state = NULL;

  return result;
}

char *read_from_minibuffer(const char *prompt, const char *initial_contents,
                           Lisp hist) {
  return read_from_minibuffer_internal(prompt, initial_contents, hist);
}

void execute_extended_command() {
  /* There is no interactive minibuffer in --batch.  Keep the native M-x
   * binding deterministic and non-blocking; callers that need completion
   * use the image-backed command index directly. */
  if (no_keys()) {
    message("M-x is unavailable in batch mode");
    return;
  }
  PrefixArg argument = prefix_arg();

  /* M-x consumes the prefix used to invoke it, but passes that prefix once
   * to the selected command.  Repeating the selected command |ARG| times is
   * observably different for virtually every non-idempotent command. */
  char prompt[64];
  if (argument.kind == PREFIX_REPEAT && argument.value == 4)
    snprintf(prompt, sizeof(prompt), "C-u M-x ");
  else if (argument.kind == PREFIX_REPEAT)
    snprintf(prompt, sizeof(prompt), "(%d) M-x ", argument.value);
  else if (argument.kind == PREFIX_MINUS)
    snprintf(prompt, sizeof(prompt), "- M-x ");
  else if (argument.kind == PREFIX_NUMBER)
    snprintf(prompt, sizeof(prompt), "%d M-x ", argument.value);
  else
    snprintf(prompt, sizeof(prompt), "M-x ");
  clear_prefix_arg();

  /* M-x completion comes from the native definition index.  Do not ask
   * the embedded image to enumerate a legacy module obarray: those
   * compatibility names are intentionally not part of Monad. */
  Lisp commands = lisp_command_names();

  Lisp hist = lisp_from_locale_symbol("extended-command-history");
  char *input = read_from_minibuffer_with_completion_display(
      prompt, NULL, commands, LISP_NIL, hist,
      MINIBUFFER_COMPLETION_COMMAND_MARGINALIA);
  lisp_drop(&commands);
  if (!input)
    return;

  if (*input) {
    /* Resolve through lisp_lookup so native commands imported into the live
     * Monad image dispatch through their editor-owned canonical procedure,
     * not the fresh image wrapper with no host interactive metadata. */
    bool command_bound = false;
    Lisp command_func = lisp_lookup(input, &command_bound);

    if (!command_bound) {
      message("No such command: %s", input);
      free(input);
      return;
    }

    if (!lisp_is_true(lisp_procedure_p(command_func))) {
      message("%s is not a command", input);
      lisp_drop(&command_func);
      free(input);
      return;
    }

    prefix_arg_set(argument);
    call_interactively(command_func);
    lisp_drop(&command_func);
    clear_prefix_arg();

    // Find key binding for this command
    const char *found_notation = NULL;

    for (size_t i = 0; i < keymap.count && !found_notation; i++) {
      KeyChordBinding *b = &keymap.bindings[i];
      if (b->action_type == ACTION_MONAD_PROC &&
          lisp_is_eq(scheme_proc_for_monad_value(b->action.monad_proc),
                     command_func))
        found_notation = b->notation;
    }

    for (int s = (int)keymap_stack_count - 1; s >= 0 && !found_notation; s--) {
      KeyChordMap *local = keymap_stack[s];
      if (!local)
        continue;
      for (size_t i = 0; i < local->count && !found_notation; i++) {
        KeyChordBinding *b = &local->bindings[i];
        if (b->action_type == ACTION_MONAD_PROC &&
            lisp_is_eq(scheme_proc_for_monad_value(b->action.monad_proc),
                       command_func))
          found_notation = b->notation;
      }
    }

    if (found_notation) {
      char prefix_str[512];
      snprintf(prefix_str, sizeof(prefix_str),
               "You can run the command '%s' with %s", input, found_notation);
      //                     TODO  I want to use    ‘  ’ but for some reason it
      //                     doesn't apply the face if i use smart quotes.
      message_for(2.0, "%s", prefix_str);

      Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
      size_t prefix_len = strlen(prefix_str) - strlen(found_notation);
      size_t notation_len = strlen(found_notation);
      int face = face_id_from_name("help-key-binding");
      put_text_property(minibuf, prefix_len, prefix_len + notation_len,
                        lisp_from_locale_symbol("face"), lisp_from_int(face));
    }
  }

  free(input);
}

bool minibuffer_reads_expression(const Buffer *buffer) {
  return completion_display == MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA &&
         selected_frame && selected_frame->wm.minibuffer_active &&
         buffer == selected_frame->wm.minibuffer_window->buffer;
}

void eval_expression() {
  // Use 'read-expression-history for eval
  Lisp hist = lisp_from_locale_symbol("read-expression-history");
  char *input;
  if (no_keys()) {
    input = batch_read_from_stdin("Eval: ", NULL, hist);
  } else {
    bool found_functions = false, found_variables = false;
    Lisp function_source =
        lisp_lookup("%find-function-completion-candidates", &found_functions);
    Lisp variable_source =
        lisp_lookup("%find-variable-completion-candidates", &found_variables);
    Lisp functions = found_functions ? lisp_call_0(function_source) : LISP_NIL;
    Lisp variables = found_variables ? lisp_call_0(variable_source) : LISP_NIL;
    Lisp lists = lisp_list_2(functions, variables);
    Lisp candidates = lisp_append(lists);
    lisp_drop(&lists);
    lisp_drop(&functions);
    lisp_drop(&variables);
    lisp_drop(&function_source);
    lisp_drop(&variable_source);
    input = read_from_minibuffer_with_completion_display(
        "Eval: ", NULL, candidates, LISP_NIL, hist,
        MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA);
    lisp_drop(&candidates);
  }

  if (input && *input) {
    lisp_eval_monad_expression(input);
  }

  free(input);
}

char *get_current_message(void) {
  Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
  if (selected_frame->wm.minibuffer_active)
    return strdup("");
  size_t len = rope_char_length(minibuf->rope);
  if (len == 0)
    return strdup("");
  size_t byte_len = 0;
  char *result = rope_to_string(minibuf->rope, &byte_len);
  if (!result)
    return strdup("");
  return result;
}

void restore_message(const char *saved) {
  if (!saved)
    return;
  if (selected_frame->wm.minibuffer_active)
    return;
  Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
  size_t len = rope_char_length(minibuf->rope);
  if (len > 0) {
    clear_text_properties(minibuf);
    minibuf->rope = rope_delete_chars(minibuf->rope, 0, len);
  }
  size_t slen = strlen(saved);
  if (slen > 0)
    minibuf->rope = rope_insert_chars(minibuf->rope, 0, saved, slen);
  selected_frame->wm.minibuffer_window->point = 0;
  selected_frame->wm.minibuffer_message_start = 0;
}

#include <libgen.h> // for dirname/basename
#include <sys/stat.h>

// Helper to check if file exists
static bool file_exists(const char *path) {
  struct stat st;
  return stat(path, &st) == 0 && S_ISREG(st.st_mode);
}

// Helper to extract directory from path
static char *get_directory_from_path(const char *path) {
  char *path_copy = strdup(path);
  char *dir = dirname(path_copy);
  char *result = strdup(dir);
  free(path_copy);
  return result;
}

// Helper to extract filename from path
static char *get_filename_from_path(const char *path) {
  char *path_copy = strdup(path);
  char *base = basename(path_copy);
  char *result = strdup(base);
  free(path_copy);
  return result;
}

#include <pwd.h>
#include <unistd.h>

// Helper to expand ~ to home directory
static char *expand_tilde(const char *path) {
  if (path[0] != '~') {
    return strdup(path);
  }

  const char *home;
  const char *rest = path + 1;

  if (path[1] == '/' || path[1] == '\0') {
    // ~/... or just ~
    home = getenv("HOME");
    if (!home) {
      struct passwd *pw = getpwuid(getuid());
      home = pw ? pw->pw_dir : ".";
    }
  } else {
    // ~username/...
    const char *slash = strchr(path, '/');
    size_t username_len = slash ? (size_t)(slash - path - 1) : strlen(path + 1);
    char username[256];
    if (username_len >= sizeof(username))
      username_len = sizeof(username) - 1;
    memcpy(username, path + 1, username_len);
    username[username_len] = '\0';

    struct passwd *pw = getpwnam(username);
    if (!pw) {
      return strdup(path); // Can't expand, return as-is
    }
    home = pw->pw_dir;
    rest = slash ? slash : "";
  }

  char *result = malloc(strlen(home) + strlen(rest) + 1);
  snprintf(result, strlen(home) + strlen(rest) + 1, "%s%s", home, rest);
  return result;
}

#include <dirent.h>

static Buffer *find_file(const char *filename) {
  TRACE_SCOPE(TRACE_FIND_FILE);
  char *input = NULL;
  bool should_free_input = false;

  if (filename == NULL || *filename == '\0') {
    Lisp read_file_name_func =
        lisp_variable_ref(lisp_c_lookup("read-file-name"));
    Lisp result = lisp_call_1(read_file_name_func,
                              lisp_from_locale_string("Find file: "));
    input = lisp_to_locale_string(result);
    should_free_input = true;
    if (!input || !*input) {
      if (input)
        free(input);
      return NULL;
    }
  } else {
    input = (char *)filename;
  }

  // Expand tilde if present
  char *expanded_input = expand_tilde(input);
  if (should_free_input)
    free(input);

  // Combine with default-directory if relative
  char full_path[PATH_MAX];
  if (expanded_input[0] == '/') {
    snprintf(full_path, PATH_MAX, "%s", expanded_input);
  } else {
    Lisp dd_val = buffer_local_value(
        lisp_from_locale_symbol("default-directory"), current_buffer);
    char *dir_owned =
        lisp_is_string(dd_val) ? lisp_to_locale_string(dd_val) : NULL;
    /* default-directory is user-facing and may use the abbreviated home
     * form ("~/").  Expand it before joining a relative filename, just
     * as we do for the filename itself; otherwise realpath() fails and
     * an existing file is incorrectly visited as a new, literal
     * "~/..." path. */
    char *expanded_dir = expand_tilde(dir_owned ? dir_owned : "./");
    snprintf(full_path, PATH_MAX, "%s/%s", expanded_dir, expanded_input);
    free(expanded_dir);
    free(dir_owned);
  }
  free(expanded_input);

  // Resolve to absolute path
  char absolute_path[PATH_MAX];
  if (realpath(full_path, absolute_path) == NULL) {
    // A new file: resolve the directory it will be created in.
    char *slash = strrchr(full_path, '/');
    char directory[PATH_MAX];
    *slash = '\0';
    bool resolved = realpath(*full_path ? full_path : "/", directory) != NULL;
    *slash = '/';
    if (!resolved || snprintf(absolute_path, PATH_MAX, "%s%s",
                              strcmp(directory, "/") == 0 ? "" : directory,
                              slash) >= PATH_MAX)
      snprintf(absolute_path, PATH_MAX, "%s", full_path);
  }

  // If it's a directory, hand off to dired
  struct stat st;
  if (stat(absolute_path, &st) == 0 && S_ISDIR(st.st_mode)) {
    // Ensure trailing slash
    size_t alen = strlen(absolute_path);
    if (alen + 2 < PATH_MAX && absolute_path[alen - 1] != '/')
      absolute_path[alen] = '/', absolute_path[alen + 1] = '\0';

    Lisp dirname = lisp_from_locale_string(absolute_path);
    bool dired_found = false;
    Lisp dired = lisp_lookup_canonical_command("dired", &dired_found);
    if (dired_found) {
      Lisp dired_result = lisp_call(dired, 1, &dirname);
      lisp_drop(&dired_result);
    }
    lisp_drop(&dired);
    lisp_drop(&dirname);
    return current_buffer;
  }

  // Check if a buffer already exists for this file
  Buffer *buf = all_buffers;
  if (buf) {
    do {
      if (buf->filename && strcmp(buf->filename, absolute_path) == 0) {
        switch_to_buffer(buf);
        message("Switched to existing buffer: %s", buf->name);
        return buf;
      }
      buf = buf->next;
    } while (buf != all_buffers);
  }

  // Create a unique buffer name from the filename
  char *base_name = get_filename_from_path(absolute_path);
  if (!base_name)
    base_name = strdup(absolute_path);
  char *buffer_name = base_name ? strdup(base_name) : NULL;
  if (!buffer_name) {
    free(base_name);
    return NULL;
  }
  int suffix = 1;
  while (get_buffer(buffer_name)) {
    free(buffer_name);
    size_t name_len = strlen(base_name) + 20;
    buffer_name = malloc(name_len);
    if (!buffer_name) {
      free(base_name);
      return NULL;
    }
    snprintf(buffer_name, name_len, "%s<%d>", base_name, suffix++);
  }

  // Create the buffer
  buf = buffer_create(buffer_name);
  free(buffer_name);
  free(base_name);

  // Set filename
  buf->filename = strdup(absolute_path);

  update_vc_mode(buf);

  // Set default-directory to the file's directory (with trailing slash)
  char *dir = get_directory_from_path(absolute_path);
  size_t dlen = strlen(dir);
  char *dir_slash = malloc(dlen + 2);
  memcpy(dir_slash, dir, dlen);
  if (dir[dlen - 1] != '/') {
    dir_slash[dlen] = '/';
    dir_slash[dlen + 1] = '\0';
  } else {
    dir_slash[dlen] = '\0';
  }
  free(dir);
  buffer_set(lisp_from_locale_symbol("default-directory"),
             lisp_from_locale_string(dir_slash), buf);
  free(dir_slash);

  // Read file contents if the file exists
  if (file_exists(absolute_path)) {
    size_t file_len;
    char *contents;
    {
      TRACE_SCOPE(TRACE_FILE_READ);
      contents = read_entire_file(absolute_path, &file_len);
      if (contents)
        file_len = hide_zeros(&contents, file_len);
    }
    if (contents) {
      {
        TRACE_SCOPE(TRACE_FILE_ROPE_INSERT);
        buf->rope = rope_insert_chars(buf->rope, 0, contents, file_len);
      }
      buf->modified = false;
      free(contents);
      visit_note_file_time(buf);
      buf->read_only = access(absolute_path, W_OK) != 0;
      if (buf->read_only)
        message("Note: file is write protected");
      else
        message("Read %zu characters from %s", file_len, absolute_path);
    } else {
      message("Error reading file: %s", absolute_path);
    }
  } else {
    message("(New file)");
    buf->modified = false;
  }

  // Switch to the new buffer
  switch_to_buffer(buf);
  buf->pt = 0;

  // Run find-file-hook
  {
    TRACE_SCOPE(TRACE_FILE_FIND_HOOK);
    run_hook("find-file-hook");
  }

  return buf;
}

// ─── Echo area ───────────────────────────────────────────────────────────────

// Append text to the *Messages* buffer, moving window points that sit at the
// old end along with the insertion, so a window showing *Messages* follows
// the log instead of drifting behind it.
static size_t utf8_message_char_count(const char *text, size_t text_len) {
  size_t chars = 0;
  for (size_t i = 0; i < text_len;) {
    size_t bytes_read = 0;
    utf8_decode(&text[i], text_len - i, &bytes_read);
    if (bytes_read == 0)
      bytes_read = 1;
    i += bytes_read;
    chars++;
  }
  return chars;
}

static void log_to_messages(const char *text, Lisp message_prop,
                            Lisp message_value) {
  Buffer *buf = get_buffer("*Messages*");
  if (!buf || !text)
    return;
  size_t text_len = strlen(text);
  if (text_len == 0)
    return;
  size_t text_chars = utf8_message_char_count(text, text_len);
  size_t old_end_pos = rope_char_length(buf->rope);
  size_t chars_added = 0;
  bool prepend_newline = old_end_pos > 0;
  if (prepend_newline) {
    chars_added++;
  }
  chars_added += text_chars;
  /* Message output is still a buffer edit: invalidate line/wrap and cursor
   * geometry caches so motion and scrolling do not use positions measured
   * against the previous log contents.  Do not record it in the user's
   * undo history or run interactive editing hooks. */
  if (prepend_newline)
    buffer_edit_insert(buf, old_end_pos, "\n", 1, 0, NULL);
  buffer_edit_insert(buf, old_end_pos + (prepend_newline ? 1 : 0), text,
                     text_len, 0, NULL);
  size_t end_pos = old_end_pos + (prepend_newline ? 1 : 0);
  if (message_prop != LISP_UNDEFINED)
    put_text_property(buf, end_pos, end_pos + text_chars, message_prop,
                      message_value);
  /* An interactive reader of *Messages* may be sitting at the old end
   * while navigating.  Appending the feedback produced by a boundary
   * command (for example, "End of buffer") must not pull that active
   * cursor down to the new end and undo the user's scroll/motion.  Passive
   * message buffers still follow the log when they were at its end. */
  if (buf->pt == old_end_pos && current_buffer != buf)
    buf->pt = old_end_pos + chars_added;
  if (selected_frame) {
    Window *leaves[MAX_LEAF_WINDOWS];
    int count =
        collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);
    for (int i = 0; i < count; i++) {
      Window *win = leaves[i];
      if (win->buffer == buf && win->point == old_end_pos &&
          win != selected_frame->wm.selected)
        win->point = old_end_pos + chars_added;
    }
  }
  buf->modified = true;
  /* Keep `message-log-max' lines, dropping several at a time. */
  int most = lisp_get_int("message-log-max", 1000);
  size_t lines = buffer_line_count(buf);
  if (most > 0 && lines > (size_t)most + (size_t)most / 10) {
    size_t end = 0;
    for (size_t extra = lines - (size_t)most; extra > 0; extra--)
      end = next_line_at_char(buf, end);
    buffer_edit_delete(buf, 0, end, 0);
  }
}

static size_t latest_messages_start;
static size_t latest_messages_chars;
static size_t latest_echo_start;
static size_t latest_echo_chars;
static bool echo_only; /* Don't log the message */

void message_apply_text_property_range(size_t start, size_t end, Lisp prop,
                                       Lisp value) {
  if (start > end || end > latest_messages_chars)
    return;
  Buffer *messages = get_buffer("*Messages*");
  if (messages)
    put_text_property(messages, latest_messages_start + start,
                      latest_messages_start + end, prop, value);
  if (selected_frame && selected_frame->wm.minibuffer_window) {
    Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
    if (minibuf && end <= latest_echo_chars)
      put_text_property(minibuf, latest_echo_start + start,
                        latest_echo_start + end, prop, value);
  }
}

static bool show_message_text(const char *formatted, Lisp message_prop,
                              Lisp message_value) {
  if (!formatted)
    return false;

  size_t msg_len = strlen(formatted);
  size_t msg_chars = utf8_message_char_count(formatted, msg_len);
  Buffer *messages = get_buffer("*Messages*");
  size_t messages_end = messages ? rope_char_length(messages->rope) : 0;
  latest_messages_start = messages_end + (messages_end > 0 ? 1 : 0);
  latest_messages_chars = msg_chars;
  latest_echo_start = 0;
  latest_echo_chars = msg_chars;

  // Batch messages still belong in *Messages*; stderr remains the visible
  // batch output, just as it is in Emacs.
  if (batch_mode) {
    fprintf(stderr, "%s\n", formatted);
    log_to_messages(formatted, message_prop, message_value);
    return true;
  }

  if (!selected_frame || !selected_frame->wm.minibuffer_window) {
    log_to_messages(formatted, message_prop, message_value);
    return true;
  }

  Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;

  if (selected_frame->wm.minibuffer_active) {
    // Clear any existing echo area message first.
    if (selected_frame->wm.minibuffer_message_start > 0) {
      size_t current_len = rope_char_length(minibuf->rope);
      if (current_len > selected_frame->wm.minibuffer_message_start) {
        size_t old_msg_len =
            current_len - selected_frame->wm.minibuffer_message_start;
        remove_text_properties(
            minibuf, selected_frame->wm.minibuffer_message_start, current_len);
        minibuf->rope = rope_delete_chars(
            minibuf->rope, selected_frame->wm.minibuffer_message_start,
            old_msg_len);
      }
      selected_frame->wm.minibuffer_message_start = 0;
    }

    // Append new message in brackets.  Rope lengths are bytes, while text
    // property positions are character positions.
    size_t original_len = rope_char_length(minibuf->rope);
    selected_frame->wm.minibuffer_message_start = original_len;
    latest_echo_start = original_len + 2;
    size_t bracket_size = msg_len + 4;
    char stackbuf[512];
    char *bracketed = stackbuf;
    if (bracket_size > sizeof(stackbuf)) {
      bracketed = malloc(bracket_size);
      if (!bracketed)
        return true;
    }
    memcpy(bracketed, " [", 2);
    memcpy(bracketed + 2, formatted, msg_len);
    bracketed[2 + msg_len] = ']';
    bracketed[3 + msg_len] = '\0';
    size_t bracket_chars = msg_chars + 3;
    minibuf->rope =
        rope_insert_chars(minibuf->rope, original_len, bracketed, msg_len + 3);

    put_text_property(minibuf, original_len, original_len + bracket_chars,
                      lisp_from_locale_symbol("read-only"), LISP_T);
    put_text_property(minibuf, original_len, original_len + bracket_chars,
                      lisp_from_locale_symbol("face"),
                      lisp_from_int(face_id_from_name("minibuffer-prompt")));
    if (message_prop != LISP_UNDEFINED)
      put_text_property(minibuf, original_len + 2, original_len + 2 + msg_chars,
                        message_prop, message_value);
    if (bracketed != stackbuf)
      free(bracketed);
  } else {
    // Minibuffer is not active - replace content.
    selected_frame->wm.minibuffer_message_start = 0;
    size_t len = rope_char_length(minibuf->rope);
    if (len > 0) {
      clear_text_properties(minibuf);
      minibuf->rope = rope_delete_chars(minibuf->rope, 0, len);
    }
    minibuf->rope = rope_insert_chars(minibuf->rope, 0, formatted, msg_len);
    if (message_prop != LISP_UNDEFINED)
      put_text_property(minibuf, 0, msg_chars, message_prop, message_value);
    selected_frame->wm.minibuffer_window->point = 0;
  }

  if (!echo_only)
    log_to_messages(formatted, message_prop, message_value);
  return true;
}

void echo_message(const char *text) {
  if (batch_mode)
    return;
  echo_only = true;
  show_message_text(text, LISP_UNDEFINED, LISP_UNDEFINED);
  echo_only = false;
}

void echo_message_face(size_t start, size_t end, const char *face) {
  if (batch_mode || end > latest_echo_chars || !selected_frame)
    return;
  Lisp property = lisp_symbol("face"), value = lisp_symbol(face);
  put_text_property(selected_frame->wm.minibuffer_window->buffer,
                    latest_echo_start + start, latest_echo_start + end,
                    property, value);
  lisp_drop(&value);
  lisp_drop(&property);
}

void message_with_text_property(const char *text, Lisp prop, Lisp value) {
  show_message_text(text, prop, value);
}

// Show `formatted` in the echo area (stderr in batch mode) and log it to
// *Messages*.  Returns false when vsnprintf rejected the format string —
// callers decide whether that leaves the echo area untouched or clears it.
static bool message_v(const char *format, va_list args) {
  va_list args_copy;
  va_copy(args_copy, args);
  int needed = vsnprintf(NULL, 0, format, args_copy) + 1;
  va_end(args_copy);

  if (needed <= 0)
    return false;

  char *formatted = malloc(needed);
  if (!formatted)
    return false;

  vsnprintf(formatted, needed, format, args);

  bool shown = show_message_text(formatted, LISP_UNDEFINED, LISP_UNDEFINED);
  free(formatted);
  return shown;
}

void message(const char *format, ...) {
  va_list args;
  va_start(args, format);
  message_v(format, args);
  va_end(args);
}

void message_for(double seconds, const char *format, ...) {
  if (!format)
    return;
  va_list args;
  va_start(args, format);
  if (!message_v(format, args)) {
    // Encoding error: historically message_for cleared the echo area.
    va_end(args);
    message("%s", "");
    return;
  }
  va_end(args);

  selected_frame->message_expiry = getTime() + seconds;
}

void clear_minibuffer_message() {
  Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;

  if (selected_frame->wm.minibuffer_active) {
    // Clear only the echo area (the [...] message part)
    if (selected_frame->wm.minibuffer_message_start > 0) {
      size_t current_len = rope_char_length(minibuf->rope);
      if (current_len > selected_frame->wm.minibuffer_message_start) {
        size_t msg_len =
            current_len - selected_frame->wm.minibuffer_message_start;
        remove_text_properties(
            minibuf, selected_frame->wm.minibuffer_message_start, current_len);
        minibuf->rope = rope_delete_chars(
            minibuf->rope, selected_frame->wm.minibuffer_message_start,
            msg_len);
        selected_frame->wm.minibuffer_message_start = 0;
      }
    }
  } else {
    // Clear entire minibuffer if not active
    size_t len = rope_char_length(minibuf->rope);
    if (len > 0) {
      clear_text_properties(minibuf);
      minibuf->rope = rope_delete_chars(minibuf->rope, 0, len);
      selected_frame->wm.minibuffer_window->point = 0;
    }
  }
}

// Helper to find the start of a completion item at or before point
static size_t find_completion_start(Buffer *buf, size_t point) {
  if (point == 0)
    return 0;

  if (completion_display == MINIBUFFER_COMPLETION_FACE_PREVIEW) {
    /* Face previews contain two tab-separated annotation columns, but
     * the whole row is one logical candidate. */
    size_t pos = point;
    while (pos > 0) {
      char c;
      rope_copy_chars(buf->rope, pos - 1, 1, &c, 1);
      if (c == '\n')
        break;
      pos--;
    }
    return pos;
  }

  // Skip backwards over the current completion until we hit:
  // - start of buffer
  // - a newline
  // - a tab
  size_t pos = point;
  while (pos > 0) {
    char c;
    rope_copy_chars(buf->rope, pos - 1, 1, &c, 1);
    if (c == '\n' || c == '\t') {
      break;
    }
    pos--;
  }

  return pos;
}

// Helper to find the end of a completion item at or after point
static size_t find_completion_end(Buffer *buf, size_t point) {
  size_t len = rope_char_length(buf->rope);
  size_t pos = point;

  while (pos < len) {
    char c;
    rope_copy_chars(buf->rope, pos, 1, &c, 1);
    if (c == '\n' || c == '\t') {
      break;
    }
    pos++;
  }

  return pos;
}

// Helper to skip to the start of the next completion item
static size_t next_completion_position(Buffer *buf, size_t point, int n) {
  size_t len = rope_char_length(buf->rope);
  size_t pos = point;

  // Find where completions actually start (after help text)
  // Look for the line that says "N possible completion"
  size_t completions_start = 0;

  for (size_t i = 0; i < len; i++) {
    char line[256];
    size_t line_len = 0;

    // Read until newline or end
    while (i + line_len < len && line_len < sizeof(line) - 1) {
      rope_copy_chars(buf->rope, i + line_len, 1, &line[line_len], 1);
      if (line[line_len] == '\n') {
        break;
      }
      line_len++;
    }
    line[line_len] = '\0';

    // Check if this is the count line
    if (strstr(line, "possible completion") != NULL) {
      // Skip to next line after the count line
      completions_start = i + line_len + 1;

      // Skip one more blank line if present
      if (completions_start < len) {
        char next;
        rope_copy_chars(buf->rope, completions_start, 1, &next, 1);
        if (next == '\n') {
          completions_start++;
        }
      }
      break;
    }

    // Skip to next line
    i += line_len;
  }

  // If we're before completions start, jump to first completion
  if (pos < completions_start) {
    pos = completions_start;
  }

  // Move n times
  for (int i = 0; i < abs(n); i++) {
    if (completion_display != MINIBUFFER_COMPLETION_STANDARD) {
      if (n > 0) {
        /* Marginalia/face previews add columns after the candidate.
         * Treat the complete display row as one item; otherwise C-n
         * lands in the description column and the next completion
         * appears to move horizontally. */
        pos = find_completion_end(buf, pos);
        while (pos < len) {
          char c;
          rope_copy_chars(buf->rope, pos, 1, &c, 1);
          if (c == '\n') {
            pos++;
            break;
          }
          pos++;
        }
        while (pos < len) {
          char c;
          rope_copy_chars(buf->rope, pos, 1, &c, 1);
          if (c != ' ' && c != '\t' && c != '\n')
            break;
          pos++;
        }
        if (pos >= len)
          pos = completions_start;
      } else {
        pos = find_completion_start(buf, pos);
        if (pos <= completions_start) {
          size_t last = len;
          if (last > completions_start) {
            char trailing;
            rope_copy_chars(buf->rope, last - 1, 1, &trailing, 1);
            if (trailing == '\n')
              last--;
          }
          pos = find_completion_start(buf, last);
        } else {
          size_t previous = pos - 1;
          while (previous > completions_start) {
            char c;
            rope_copy_chars(buf->rope, previous - 1, 1, &c, 1);
            if (c == '\n')
              break;
            previous--;
          }
          pos = previous;
        }
      }
      continue;
    }

    if (n > 0) {
      // Move forward
      // Skip to end of current completion
      pos = find_completion_end(buf, pos);

      // Skip whitespace (tabs, spaces, newlines)
      while (pos < len) {
        char c;
        rope_copy_chars(buf->rope, pos, 1, &c, 1);
        if (c != ' ' && c != '\t' && c != '\n') {
          break;
        }
        pos++;
      }

      // If we hit the end, wrap to first completion
      if (pos >= len) {
        pos = completions_start;
      }
    } else {
      // Move backward
      // Skip to start of current completion
      pos = find_completion_start(buf, pos);

      // If we're at the start already, skip back
      if (pos > completions_start) {
        pos--;
      }

      // Skip whitespace backwards
      while (pos > completions_start) {
        char c;
        rope_copy_chars(buf->rope, pos, 1, &c, 1);
        if (c != ' ' && c != '\t' && c != '\n') {
          break;
        }
        pos--;
      }

      // If we went before completions start, wrap to end
      if (pos < completions_start) {
        pos = len;
        // Skip back over trailing whitespace
        while (pos > completions_start) {
          pos--;
          char c;
          rope_copy_chars(buf->rope, pos, 1, &c, 1);
          if (c != ' ' && c != '\t' && c != '\n') {
            pos++;
            break;
          }
        }
      }

      // Now find the start of this completion
      pos = find_completion_start(buf, pos);
    }
  }

  return pos;
}

static char *get_completion_at_point(Buffer *buf, size_t point) {
  size_t start = find_completion_start(buf, point);
  size_t end = find_completion_end(buf, point);

  if (start >= end) {
    return strdup("");
  }

  size_t len = end - start;
  char *text = malloc(len * 4 + 1); // UTF-8 safety
  if (!text)
    return strdup("");

  size_t copied = rope_copy_chars(buf->rope, start, len, text, len * 4);
  text[copied] = '\0';

  // Trim trailing whitespace
  while (copied > 0 && (text[copied - 1] == ' ' || text[copied - 1] == '\t')) {
    text[--copied] = '\0';
  }

  return text;
}

// Helper to clear all completions-highlight faces
static void clear_completion_highlights(Buffer *buf) {
  size_t len = rope_char_length(buf->rope);
  if (len == 0)
    return;

  Lisp face_sym = lisp_from_locale_symbol("face");
  int highlight_face = face_id_from_name("completions-highlight");

  // Remove highlight face from entire buffer
  for (size_t i = 0; i < len; i++) {
    Lisp face_val = get_text_property(buf, i, face_sym);
    if (lisp_is_integer(face_val) && lisp_to_int(face_val) == highlight_face) {
      remove_text_properties(buf, i, i + 1);
    }
  }
}

// Helper to highlight the completion at point
static void highlight_completion_at_point(Buffer *buf, size_t point) {
  size_t start = find_completion_start(buf, point);
  size_t end = find_completion_end(buf, point);

  if (start >= end)
    return;

  Lisp face_sym = lisp_from_locale_symbol("face");
  int highlight_face = face_id_from_name("completions-highlight");

  // Apply highlight face to the completion
  put_text_property(buf, start, end, face_sym, lisp_from_int(highlight_face));
}

static void insert_completion_into_minibuffer(const char *completion) {
  if (!selected_frame->wm.minibuffer_active)
    return;
  char *input = get_minibuffer_contents();
  char *full = completion_full_input(input, strdup(completion));
  free(input);
  if (!full)
    return;
  completion = full;

  Buffer *mb = selected_frame->wm.minibuffer_window->buffer;

  // Find where the prompt ends
  size_t prompt_end = 0;
  Lisp field_sym = lisp_from_locale_symbol("field");
  size_t total_len = rope_char_length(mb->rope);

  for (size_t i = 0; i < total_len; i++) {
    Lisp field = get_text_property(mb, i, field_sym);
    if (lisp_is_false(field) || lisp_is_null(field)) {
      prompt_end = i;
      break;
    }
  }

  // Delete old input
  size_t old_len = total_len - prompt_end;
  if (old_len > 0) {
    remove_text_properties(mb, prompt_end, total_len);
    mb->rope = rope_delete_chars(mb->rope, prompt_end, old_len);
  }

  // Insert new completion
  size_t comp_len = strlen(completion);
  mb->rope = rope_insert_chars(mb->rope, prompt_end, completion, comp_len);
  mb->pt = prompt_end + comp_len;
  selected_frame->wm.minibuffer_window->point = mb->pt;
  free(full);
}

static void minibuffer_next_completion(int n) {
  if (vertico_active()) {
    vertico_next(n);
    vertico_render_later();
    return;
  }

  // Get the *Completions* buffer
  Buffer *completions_buf = get_buffer("*Completions*");
  if (!completions_buf) {
    message("No completions window");
    return;
  }

  // Find the window showing completions
  Window *leaves[MAX_LEAF_WINDOWS];
  int window_count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  Window *completions_window = NULL;
  for (int i = 0; i < window_count; i++) {
    if (leaves[i]->buffer == completions_buf) {
      completions_window = leaves[i];
      break;
    }
  }

  if (!completions_window) {
    message("No completions window");
    return;
  }

  // Clear previous highlights
  clear_completion_highlights(completions_buf);

  // Move to next completion
  size_t new_point =
      next_completion_position(completions_buf, completions_window->point, n);

  completions_window->point = new_point;
  completions_buf->pt = new_point;

  // Completion navigation changes the point of a non-selected window.
  // The normal command-loop scroll pass is allowed to use the minibuffer as
  // its current buffer, so make the completion window's visibility update
  // explicit here.  This is what makes held C-n/C-p follow the highlight
  // instead of leaving the selected row below the viewport.
  update_window_scroll(completions_window);

  // Highlight the new completion
  highlight_completion_at_point(completions_buf, new_point);

  // Get the completion text at the new position
  char *completion = get_completion_at_point(completions_buf, new_point);

  // Check if minibuffer-completion-auto-choose is set
  bool auto_choose = lisp_get_bool("minibuffer-completion-auto-choose", false);

  if (auto_choose && completion && *completion) {
    // Insert the completion into the minibuffer
    insert_completion_into_minibuffer(completion);
  }

  free(completion);
}

static void minibuffer_previous_completion(int n) {
  minibuffer_next_completion(-n);
}

static void minibuffer_choose_completion() {
  if (vertico_active()) {
    minibuffer_exit_input();
    return;
  }

  // Get the *Completions* buffer
  Buffer *completions_buf = get_buffer("*Completions*");
  if (!completions_buf) {
    message("No completions");
    return;
  }

  // Find the window showing completions
  Window *leaves[MAX_LEAF_WINDOWS];
  int window_count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  Window *completions_window = NULL;
  for (int i = 0; i < window_count; i++) {
    if (leaves[i]->buffer == completions_buf) {
      completions_window = leaves[i];
      break;
    }
  }

  if (!completions_window) {
    message("No completions");
    return;
  }

  // Get the completion at point
  char *completion =
      get_completion_at_point(completions_buf, completions_window->point);

  if (!completion || !*completion) {
    free(completion);
    message("No completion at point");
    return;
  }

  // Insert it into the minibuffer
  insert_completion_into_minibuffer(completion);
  free(completion);

  // Exit
  if (selected_frame->wm.minibuffer_active) {
    minibuffer_result = get_minibuffer_contents();
    minibuffer_exit_requested = true;
    minibuffer_abort_requested = false;
  }
}

/// Lisp bindings

static Lisp lisp_read_from_minibuffer(Lisp prompt, Lisp initial, Lisp hist) {
  if (!lisp_is_string(prompt)) {
    lisp_wrong_type_arg("read-from-minibuffer", 1, prompt);
  }

  char *prompt_str = lisp_to_locale_string(prompt);
  char *initial_str = NULL;

  if (!LISP_UNBOUND_P(initial) && lisp_is_string(initial)) {
    initial_str = lisp_to_locale_string(initial);
  }

  // Pass hist through (can be #f, #t, symbol, or unbound)
  char *result = read_from_minibuffer(prompt_str, initial_str, hist);

  free(prompt_str);
  if (initial_str)
    free(initial_str);

  quit_unless(result);
  Lisp result_lisp = lisp_from_locale_string(result);
  free(result);

  return result_lisp;
}

static MinibufferCompletionDisplay
minibuffer_annotation_display(Lisp style_value);

static Lisp lisp_read_from_minibuffer_with_completion(Lisp prompt, Lisp initial,
                                                      Lisp collection,
                                                      Lisp predicate,
                                                      Lisp hist) {
  if (!lisp_is_string(prompt))
    lisp_wrong_type_arg("read-from-minibuffer-with-completion", 1, prompt);

  char *prompt_str = lisp_to_locale_string(prompt);
  char *initial_str = NULL;

  if (!LISP_UNBOUND_P(initial) && lisp_is_string(initial))
    initial_str = lisp_to_locale_string(initial);

  char *result = read_from_minibuffer_with_completion(
      prompt_str, initial_str,
      LISP_UNBOUND_P(collection) ? LISP_NIL : collection,
      LISP_UNBOUND_P(predicate) ? LISP_NIL : predicate,
      LISP_UNBOUND_P(hist) ? LISP_NIL : hist);

  free(prompt_str);
  if (initial_str)
    free(initial_str);

  quit_unless(result);
  Lisp result_lisp = lisp_from_locale_string(result ? result : "");
  free(result);
  return result_lisp;
}

static Lisp lisp_read_from_minibuffer_with_library_completion(
    Lisp prompt, Lisp initial, Lisp collection, Lisp predicate, Lisp hist) {
  if (!lisp_is_string(prompt))
    lisp_wrong_type_arg("read-from-minibuffer-with-library-completion", 1,
                        prompt);

  char *prompt_str = lisp_to_locale_string(prompt);
  char *initial_str = !LISP_UNBOUND_P(initial) && lisp_is_string(initial)
                          ? lisp_to_locale_string(initial)
                          : NULL;
  char *result = read_from_minibuffer_with_completion_display(
      prompt_str, initial_str,
      LISP_UNBOUND_P(collection) ? LISP_NIL : collection,
      LISP_UNBOUND_P(predicate) ? LISP_NIL : predicate,
      LISP_UNBOUND_P(hist) ? LISP_NIL : hist,
      MINIBUFFER_COMPLETION_LIBRARY_MARGINALIA);
  free(prompt_str);
  free(initial_str);
  quit_unless(result);
  Lisp result_lisp = lisp_from_locale_string(result ? result : "");
  free(result);
  return result_lisp;
}

/* (read-from-minibuffer-annotated PROMPT COLLECTION HISTORY STYLE): the
 * annotations are those of STYLE, as in `minibuffer-completion-annotation'. */
static Lisp lisp_read_from_minibuffer_annotated(Lisp prompt, Lisp collection,
                                                Lisp history, Lisp style) {
  if (!lisp_is_string(prompt))
    lisp_wrong_type_arg("read-from-minibuffer-annotated", 1, prompt);
  char *result = read_from_minibuffer_with_completion_display(
      lisp_c_string(prompt), NULL, collection, LISP_NIL, history,
      minibuffer_annotation_display(style));
  quit_unless(result);
  Lisp text = lisp_from_locale_string(result ? result : "");
  free(result);
  return text;
}

static Lisp lisp_execute_extended_command(void) {
  execute_extended_command();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_eval_expression(void) {
  eval_expression();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_find_file(Lisp filename) {
  char *filename_str = NULL;

  // Check if filename argument was provided
  if (!LISP_UNBOUND_P(filename)) {
    if (!lisp_is_string(filename)) {
      lisp_wrong_type_arg("find-file", 1, filename);
    }
    filename_str = lisp_to_locale_string(filename);
  }

  Buffer *buf = find_file(filename_str);

  if (filename_str)
    free(filename_str);

  if (buf) {
    return get_or_make_buffer_object(buf);
  }

  return LISP_NIL;
}

static Lisp lisp_find_file_noselect(Lisp filename) {
  if (!lisp_is_string(filename))
    lisp_wrong_type_arg("find-file-noselect", 1, filename);
  char *filename_str = lisp_to_locale_string(filename);
  Buffer *saved_current = current_buffer;
  size_t saved_current_point = saved_current ? saved_current->pt : 0;
  Window *saved_window = selected_frame ? selected_frame->wm.selected : NULL;
  Buffer *saved_window_buffer = saved_window ? saved_window->buffer : NULL;
  size_t saved_window_point = saved_window ? saved_window->point : 0;

  Buffer *buffer = find_file(filename_str);
  free(filename_str);

  if (saved_window && saved_window_buffer) {
    switch_to_buffer(saved_window_buffer);
    saved_window->point = saved_window_point;
  }
  if (saved_current) {
    current_buffer = saved_current;
    saved_current->pt = saved_current_point;
  }
  return buffer ? get_or_make_buffer_object(buffer) : LISP_NIL;
}

static const char *lisp_find_file_doc =
    "Visit FILE and display its contents in a buffer.\n"
    "Interactively, read FILE with minibuffer completion.";

/* These commands were formerly supplied by the legacy frame library.  They
 * are kept native now that the startup image is Monad-only, so C-x 5 bindings
 * always resolve to a stable editor procedure. */
static Lisp lisp_switch_to_buffer_other_frame(Lisp buffer) {
  Lisp frame = lisp_call_named("make-frame-command", 0, NULL);
  lisp_drop(&frame);
  return lisp_call_named("switch-to-buffer", 1, &buffer);
}

static Lisp lisp_find_file_other_frame(Lisp filename) {
  Lisp frame = lisp_call_named("make-frame-command", 0, NULL);
  lisp_drop(&frame);
  return lisp_find_file(filename);
}

static Lisp lisp_find_file_read_only_other_frame(Lisp filename) {
  Lisp frame = lisp_call_named("make-frame-command", 0, NULL);
  lisp_drop(&frame);

  Lisp buffer = lisp_find_file(filename);
  Lisp enabled = lisp_int(1);
  Lisp ignored = lisp_call_named("read-only-mode", 1, &enabled);
  lisp_drop(&ignored);
  lisp_drop(&enabled);
  return buffer;
}

static Lisp lisp_dired_other_frame(Lisp dirname) {
  return lisp_find_file_other_frame(dirname);
}

static Lisp lisp_display_buffer_other_frame(Lisp buffer_or_name) {
  Lisp frame = lisp_call_named("make-frame-command", 0, NULL);
  Lisp window = lisp_call_named("frame-selected-window", 1, &frame);
  Lisp args[] = {window, buffer_or_name};
  Lisp ignored = lisp_call_named("set-window-buffer", 2, args);
  lisp_drop(&ignored);
  lisp_drop(&window);
  lisp_drop(&frame);

  /* make-frame-command selects the new frame.  Return to the previous
   * frame, matching display-buffer-other-frame's non-selecting contract. */
  return lisp_call_named("other-frame", 0, NULL);
}

static Lisp lisp_keyboard_quit(void) {
  keyboard_quit();
  lisp_throw("quit", LISP_NIL);
  return LISP_NIL;
}

static Lisp lisp_clear_minibuffer_message(void) {
  clear_minibuffer_message();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_complete_and_exit(void) {
  minibuffer_complete_and_exit();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_complete(void) {
  minibuffer_complete();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_all_completions(Lisp string, Lisp collection, Lisp predicate) {
  if (!lisp_is_string(string)) {
    lisp_wrong_type_arg("all-completions", 1, string);
  }

  return completion_query(GLEMAX_COMPLETION_ALL, string, collection, predicate);
}

static Lisp lisp_try_completion(Lisp string, Lisp collection, Lisp predicate) {
  if (!lisp_is_string(string)) {
    lisp_wrong_type_arg("try-completion", 1, string);
  }

  return completion_query(GLEMAX_COMPLETION_TRY, string, collection, predicate);
}

static Lisp lisp_test_completion(Lisp string, Lisp collection, Lisp predicate) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("test-completion", 1, string);
  return completion_query(GLEMAX_COMPLETION_TEST, string, collection,
                          predicate);
}

static Lisp lisp_minibuffer_next_completion(Lisp n) {
  int count = 1;
  if (lisp_is_null(n))
    n = NULL;
  if (!LISP_UNBOUND_P(n)) {
    if (!lisp_is_integer(n)) {
      lisp_wrong_type_arg("minibuffer-next-completion", 1, n);
    }
    count = lisp_to_int(n);
  }

  minibuffer_next_completion(count);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_previous_completion(Lisp n) {
  int count = 1;
  if (lisp_is_null(n))
    n = NULL;
  if (!LISP_UNBOUND_P(n)) {
    if (!lisp_is_integer(n)) {
      lisp_wrong_type_arg("minibuffer-previous-completion", 1, n);
    }
    count = lisp_to_int(n);
  }

  minibuffer_previous_completion(count);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_choose_completion(void) {
  minibuffer_choose_completion();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_vertico_clear(void) {
  vertico_clear();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_contents(void) {
  char *contents = get_minibuffer_contents();
  Lisp result = lisp_from_locale_string(contents ? contents : "");
  free(contents);
  return result;
}

static Lisp lisp_minibuffer_vertico_render(void) {
  vertico_render();
  return LISP_UNSPECIFIED;
}

/* The same, but not before it can be seen. */
static Lisp lisp_minibuffer_vertico_exhibit(void) {
  vertico_render_later();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_set_completion_render_function(Lisp function) {
  if (!lisp_is_false(function) && !lisp_is_procedure(function))
    lisp_wrong_type_arg("minibuffer-set-completion-render-function", 1,
                        function);
  return lisp_from_bool(vertico_set_renderer(function));
}

static Lisp lisp_minibuffer_set_completion_row_function(Lisp function,
                                                        Lisp column) {
  vertico_set_row_function(function, column);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_minibuffer_exit_input(void) {
  minibuffer_exit_input();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minibuffer_rows_left(void) {
  return lisp_from_int(minibuffer_rows_left());
}

static Lisp lisp_minibuffer_completion_index(void) {
  return lisp_from_int(vertico_index());
}

static Lisp lisp_minibuffer_completion_total(void) {
  return lisp_from_int(vertico_total());
}

static Lisp lisp_minibuffer_completion_goto(Lisp index) {
  if (!lisp_is_integer(index))
    lisp_wrong_type_arg("minibuffer-completion-goto", 1, index);
  vertico_goto(lisp_to_int(index));
  return LISP_UNSPECIFIED;
}

static MinibufferCompletionDisplay
minibuffer_annotation_display(Lisp style_value) {
  if (LISP_UNBOUND_P(style_value) || lisp_is_false(style_value))
    return completion_display;
  if (!lisp_is_symbol(style_value))
    lisp_wrong_type_arg("minibuffer-completion-annotation", 2, style_value);

  const char *style = lisp_symbol_name(style_value);
  if (strcmp(style, "variable") == 0)
    return MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA;
  if (strcmp(style, "function") == 0)
    return MINIBUFFER_COMPLETION_FUNCTION_MARGINALIA;
  if (strcmp(style, "expression") == 0)
    return MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA;
  if (strcmp(style, "library") == 0)
    return MINIBUFFER_COMPLETION_LIBRARY_MARGINALIA;
  if (strcmp(style, "command") == 0)
    return MINIBUFFER_COMPLETION_COMMAND_MARGINALIA;
  if (strcmp(style, "file") == 0)
    return MINIBUFFER_COMPLETION_FILE_MARGINALIA;
  if (strcmp(style, "buffer") == 0)
    return MINIBUFFER_COMPLETION_BUFFER_MARGINALIA;
  if (strcmp(style, "theme") == 0)
    return MINIBUFFER_COMPLETION_THEME_MARGINALIA;
  lisp_errorf("minibuffer-completion-annotation",
              "unknown annotation style: %s", style);
  return completion_display;
}

/* What kind of thing is being completed, as a symbol, or nil. */
static Lisp lisp_minibuffer_completion_category(void) {
  static const struct {
    MinibufferCompletionDisplay display;
    const char *name;
  } categories[] = {
      {MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA, "variable"},
      {MINIBUFFER_COMPLETION_FUNCTION_MARGINALIA, "function"},
      {MINIBUFFER_COMPLETION_LIBRARY_MARGINALIA, "library"},
      {MINIBUFFER_COMPLETION_THEME_MARGINALIA, "theme"},
      {MINIBUFFER_COMPLETION_COMMAND_MARGINALIA, "command"},
      {MINIBUFFER_COMPLETION_FILE_MARGINALIA, "file"},
      {MINIBUFFER_COMPLETION_BUFFER_MARGINALIA, "buffer"},
      {MINIBUFFER_COMPLETION_FACE_PREVIEW, "face"},
  };
  for (size_t i = 0; i < sizeof(categories) / sizeof(*categories); i++)
    if (categories[i].display == completion_display)
      return lisp_from_locale_symbol(categories[i].name);
  return lisp_own(LISP_NIL);
}

/* The file that CANDIDATE stands for, given the directory of the input. */
static Lisp lisp_minibuffer_completion_file(Lisp candidate) {
  if (!lisp_is_string(candidate))
    lisp_wrong_type_arg("minibuffer-completion-file", 1, candidate);
  char *input = get_minibuffer_contents();
  char *full =
      completion_full_input(input ? input : "", lisp_to_locale_string(candidate));
  Lisp result = lisp_from_locale_string(full ? full : "");
  free(full);
  free(input);
  return result;
}

static Lisp lisp_minibuffer_completion_annotation(Lisp candidate_value,
                                                  Lisp style_value) {
  struct timespec profile_start = {0};
  if (vertico_profile_active)
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  if (!lisp_is_string(candidate_value))
    lisp_wrong_type_arg("minibuffer-completion-annotation", 1, candidate_value);
  MinibufferCompletionDisplay display =
      minibuffer_annotation_display(style_value);
  char *candidate = lisp_to_locale_string(candidate_value);
  if (!candidate) {
    if (vertico_profile_active)
      vertico_profile_annotation(profile_start);
    return lisp_own(LISP_NIL);
  }

  char *description = NULL;
  VariableCompletionStyle variable_style = {0};
  FunctionCompletionStyle function_style = {0};
  int type_face = -1, value_face = -1, documentation_face = -1;
  size_t type_chars = 0, value_chars = 0, documentation_start = 0;
  size_t value_start = 9;
  int path_face = -1;
  size_t documentation_chars = 0;
  if (display == MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA) {
    description = variable_completion_description(candidate, &variable_style);
    type_face = variable_style.type_face;
    value_face = variable_style.value_face;
    value_start = variable_style.value_start;
    documentation_face = variable_style.documentation_face;
    type_chars = variable_style.type_chars;
    value_chars = variable_style.value_chars;
    documentation_start = variable_style.documentation_start;
    documentation_chars = variable_style.documentation_chars;
  } else if (display == MINIBUFFER_COMPLETION_FUNCTION_MARGINALIA) {
    description = function_completion_description(candidate, &function_style);
    type_face = function_style.type_face;
    documentation_face = function_style.documentation_face;
    type_chars = function_style.type_chars;
    documentation_start = function_style.documentation_start;
    documentation_chars = function_style.documentation_chars;
  } else if (display == MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA) {
    description = expression_completion_description(candidate, &function_style);
    type_face = function_style.type_face;
    documentation_face = function_style.documentation_face;
    type_chars = function_style.type_chars;
    documentation_start = function_style.documentation_start;
    documentation_chars = function_style.documentation_chars;
  } else if (display == MINIBUFFER_COMPLETION_LIBRARY_MARGINALIA) {
    description = library_completion_description(candidate, &variable_style);
    type_face = variable_style.type_face;
    value_face = variable_style.value_face;
    value_start = variable_style.value_start;
    documentation_face = variable_style.documentation_face;
    path_face = variable_style.path_face;
    type_chars = variable_style.type_chars;
    value_chars = variable_style.value_chars;
    documentation_start = variable_style.documentation_start;
    documentation_chars = variable_style.documentation_chars;
  } else if (display == MINIBUFFER_COMPLETION_THEME_MARGINALIA) {
    description = theme_completion_description(candidate, &variable_style);
    type_face = variable_style.type_face;
    value_face = variable_style.value_face;
    value_start = variable_style.value_start;
    documentation_face = variable_style.documentation_face;
    type_chars = variable_style.type_chars;
    value_chars = variable_style.value_chars;
    documentation_start = variable_style.documentation_start;
    documentation_chars = variable_style.documentation_chars;
    path_face = variable_style.path_face;
  }
  if (display == MINIBUFFER_COMPLETION_COMMAND_MARGINALIA ||
      display == MINIBUFFER_COMPLETION_BUFFER_MARGINALIA) {
    description =
        display == MINIBUFFER_COMPLETION_COMMAND_MARGINALIA
            ? command_completion_description(candidate, &variable_style)
            : buffer_completion_description(candidate, &variable_style);
    type_face = variable_style.type_face;
    value_face = variable_style.value_face;
    value_start = variable_style.value_start;
    documentation_face = variable_style.documentation_face;
    type_chars = variable_style.type_chars;
    value_chars = variable_style.value_chars;
    documentation_start = variable_style.documentation_start;
    documentation_chars = variable_style.documentation_chars;
  }
  const char *key = display == MINIBUFFER_COMPLETION_COMMAND_MARGINALIA
                        ? command_key(candidate)
                        : NULL;
  free(candidate);
  if (!description) {
    if (vertico_profile_active)
      vertico_profile_annotation(profile_start);
    return lisp_own(LISP_NIL);
  }

  Lisp text = lisp_from_locale_string(description);
  Lisp result = lisp_list_n(
      text, lisp_from_int(type_face), lisp_from_int(value_face),
      lisp_from_int(documentation_face), lisp_from_size_t(type_chars),
      lisp_from_size_t(value_chars), lisp_from_size_t(documentation_start),
      lisp_from_size_t(documentation_chars), lisp_from_size_t(value_start),
      lisp_from_int(path_face), lisp_from_locale_string(key ? key : ""),
      NULL);
  lisp_drop(&text);
  free(description);
  if (vertico_profile_active)
    vertico_profile_annotation(profile_start);
  return result;
}

// Lisp bindings for history

static Lisp lisp_previous_history_element(Lisp n) {
  int count = 1;
  if (lisp_is_null(n))
    n = NULL;
  if (!LISP_UNBOUND_P(n)) {
    if (!lisp_is_integer(n)) {
      lisp_wrong_type_arg("minibuffer-previous-history-element", 1, n);
    }
    count = lisp_to_int(n);
  }

  minibuffer_previous_history_element(count);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_next_history_element(Lisp n) {
  int count = 1;
  if (lisp_is_null(n))
    n = NULL;
  if (!LISP_UNBOUND_P(n)) {
    if (!lisp_is_integer(n)) {
      lisp_wrong_type_arg("minibuffer-next-history-element", 1, n);
    }
    count = lisp_to_int(n);
  }

  minibuffer_next_history_element(count);
  return LISP_UNSPECIFIED;
}

static void minibuffer_next_completion_command(void) {
  minibuffer_next_completion(1);
}
static void minibuffer_previous_completion_command(void) {
  minibuffer_previous_completion(1);
}
static void previous_history_element_command(void) {
  minibuffer_previous_history_element(1);
}
static void next_history_element_command(void) {
  minibuffer_next_history_element(1);
}

static Lisp lisp_current_message(void) {
  char *msg = get_current_message();
  Lisp result = lisp_from_locale_string(msg);
  free(msg);
  return result;
}

static Lisp lisp_restore_message(Lisp saved) {
  if (lisp_is_string(saved)) {
    char *s = lisp_to_locale_string(saved);
    restore_message(s);
    free(s);
  } else {
    restore_message("");
  }
  return LISP_UNSPECIFIED;
}

static Lisp lisp_with_temp_message(Lisp msg_lisp, Lisp thunk) {
  char *saved = get_current_message();

  if (lisp_is_string(msg_lisp)) {
    char *msg = lisp_to_locale_string(msg_lisp);
    message("%s", msg);
    free(msg);
  }

  Lisp result = lisp_call_0(thunk);

  restore_message(saved);
  free(saved);
  return result;
}

void init_minibuf_bindings(void) {
  lisp_c_define_gsubr("read-from-minibuffer", 1, 2, 0,
                      lisp_read_from_minibuffer);
  lisp_c_define_gsubr("read-from-minibuffer-annotated", 4, 0, 0,
                      lisp_read_from_minibuffer_annotated);
  lisp_c_define_gsubr("read-from-minibuffer-with-completion", 3, 2, 0,
                      lisp_read_from_minibuffer_with_completion);
  lisp_c_define_gsubr("read-from-minibuffer-with-library-completion", 3, 2, 0,
                      lisp_read_from_minibuffer_with_library_completion);

  lisp_c_define_gsubr("read-file-name", 1, 5, 0, read_file_name);
  lisp_c_define_gsubr("read-file-name--read", 1, 2, 0, lisp_read_file_name);
  lisp_c_define_gsubr("file-name-completion", 3, 0, 0,
                      lisp_file_name_completion);
  lisp_c_define_gsubr("execute-extended-command", 0, 0, 0,
                      lisp_execute_extended_command);
  lisp_c_define_gsubr("eval-expression", 0, 0, 0, lisp_eval_expression);
  lisp_c_define_gsubr("find-file", 1, 0, 0, lisp_find_file);
  lisp_c_define_gsubr("find-file-noselect", 1, 0, 0, lisp_find_file_noselect);
  {
    Lisp procedure = lisp_variable_ref(lisp_c_lookup("find-file-noselect"));
    lisp_set_procedure_property_x(
        procedure, lisp_from_utf8_symbol("documentation"),
        lisp_from_utf8_string(
            "Visit FILE and return its buffer without leaving it selected. "
            "Run `find-file-hook' for a newly visited file."));
    lisp_drop(&procedure);
  }
  finish_command("execute-extended-command", "",
                 "Read a command name and call it interactively.");
  finish_command("eval-expression", "",
                 "Evaluate an expression read from the minibuffer.");
  /* init.mon remains the owner of the key bindings.  Registering the
   * actions here only selects the direct native lifecycle for these
   * recursive minibuffer entry points, avoiding a transient image wrapper
   * when M-x or M-: is pressed. */
  lisp_register_native_command("execute-extended-command",
                               execute_extended_command);
  lisp_register_native_command("eval-expression", eval_expression);
  finish_command("find-file", "fFind file: ", lisp_find_file_doc);
  lisp_c_define_gsubr("switch-to-buffer-other-frame", 1, 0, 0,
                      lisp_switch_to_buffer_other_frame);
  lisp_c_define_gsubr("find-file-other-frame", 1, 0, 0,
                      lisp_find_file_other_frame);
  lisp_c_define_gsubr("find-file-read-only-other-frame", 1, 0, 0,
                      lisp_find_file_read_only_other_frame);
  lisp_c_define_gsubr("dired-other-frame", 1, 0, 0, lisp_dired_other_frame);
  lisp_c_define_gsubr("display-buffer-other-frame", 1, 0, 0,
                      lisp_display_buffer_other_frame);
  finish_command("switch-to-buffer-other-frame", "B",
                 "Switch to BUFFER in a new frame.");
  finish_command("find-file-other-frame", "f", "Visit FILE in a new frame.");
  finish_command("find-file-read-only-other-frame", "f",
                 "Visit FILE read-only in a new frame.");
  finish_command("dired-other-frame", "D", "Visit DIRECTORY in a new frame.");
  finish_command("display-buffer-other-frame", "B",
                 "Display BUFFER in a new frame without selecting it.");
  lisp_c_define_gsubr("keyboard-quit", 0, 0, 0, lisp_keyboard_quit);
  finish_command("keyboard-quit", "", "Signal a `quit' condition.");
  lisp_c_define_gsubr("clear-minibuffer-message", 0, 0, 0,
                      lisp_clear_minibuffer_message);
  lisp_c_define_gsubr("minibuffer-complete-and-exit", 0, 0, 0,
                      lisp_minibuffer_complete_and_exit);
  lisp_c_define_gsubr("minibuffer-complete", 0, 0, 0, lisp_minibuffer_complete);
  finish_command("minibuffer-complete", "",
                 "Complete the minibuffer contents at point.");
  finish_command("minibuffer-complete-and-exit", "",
                 "Complete the minibuffer contents and accept the result.");
  /* Completion runs recursively inside M-x and other minibuffer readers.
   * Keep these host commands on the native dispatch path rather than wrapping
   * them as image procedures and crossing back into the same C event loop. */
  lisp_register_native_command("minibuffer-complete", minibuffer_complete);
  lisp_register_native_command("minibuffer-complete-and-exit",
                               minibuffer_complete_and_exit);
  lisp_c_define_gsubr("all-completions", 2, 1, 0, lisp_all_completions);
  lisp_c_define_gsubr("try-completion", 2, 1, 0, lisp_try_completion);
  lisp_c_define_gsubr("test-completion", 2, 1, 0, lisp_test_completion);
  lisp_c_define_gsubr("minibuffer-next-completion", 0, 1, 0,
                      lisp_minibuffer_next_completion);
  lisp_c_define_gsubr("minibuffer-previous-completion", 0, 1, 0,
                      lisp_minibuffer_previous_completion);
  lisp_c_define_gsubr("minibuffer-choose-completion", 0, 0, 0,
                      lisp_minibuffer_choose_completion);
  lisp_c_define_gsubr("minibuffer-vertico-clear", 0, 0, 0,
                      lisp_minibuffer_vertico_clear);
  lisp_c_define_gsubr("minibuffer-contents", 0, 0, 0, lisp_minibuffer_contents);
  lisp_c_define_gsubr("minibuffer-set-completion-row-function", 2, 0, 0,
                      lisp_minibuffer_set_completion_row_function);
  lisp_c_define_gsubr("minibuffer-vertico-exhibit", 0, 0, 0,
                      lisp_minibuffer_vertico_exhibit);
  lisp_c_define_gsubr("minibuffer-vertico-render", 0, 0, 0,
                      lisp_minibuffer_vertico_render);
  lisp_c_define_gsubr("minibuffer-set-completion-render-function", 1, 0, 0,
                      lisp_minibuffer_set_completion_render_function);
  lisp_c_define_gsubr("minibuffer-exit-input", 0, 0, 0,
                      lisp_minibuffer_exit_input);
  lisp_c_define_gsubr("minibuffer-rows-left", 0, 0, 0,
                      lisp_minibuffer_rows_left);
  lisp_c_define_gsubr("minibuffer-completion-index", 0, 0, 0,
                      lisp_minibuffer_completion_index);
  lisp_c_define_gsubr("minibuffer-completion-total", 0, 0, 0,
                      lisp_minibuffer_completion_total);
  lisp_c_define_gsubr("minibuffer-completion-goto", 1, 0, 0,
                      lisp_minibuffer_completion_goto);
  lisp_c_define_gsubr("minibuffer-completion-category", 0, 0, 0,
                      lisp_minibuffer_completion_category);
  lisp_c_define_gsubr("minibuffer-completion-file", 1, 0, 0,
                      lisp_minibuffer_completion_file);
  lisp_c_define_gsubr("minibuffer-completion-annotation", 1, 1, 0,
                      lisp_minibuffer_completion_annotation);
  lisp_c_define_gsubr("previous-history-element", 0, 1, 0,
                      lisp_previous_history_element);
  lisp_c_define_gsubr("next-history-element", 0, 1, 0,
                      lisp_next_history_element);
  finish_command("minibuffer-next-completion", "",
                 "Move to the next completion candidate.");
  finish_command("minibuffer-previous-completion", "",
                 "Move to the previous completion candidate.");
  finish_command("previous-history-element", "",
                 "Move to the previous minibuffer history element.");
  finish_command("next-history-element", "",
                 "Move to the next minibuffer history element.");
  lisp_register_native_command("minibuffer-next-completion",
                               minibuffer_next_completion_command);
  lisp_register_native_command("minibuffer-previous-completion",
                               minibuffer_previous_completion_command);
  lisp_register_native_command("previous-history-element",
                               previous_history_element_command);
  lisp_register_native_command("next-history-element",
                               next_history_element_command);
  lisp_c_define_gsubr("current-message", 0, 0, 0, lisp_current_message);
  lisp_c_define_gsubr("restore-message", 1, 0, 0, lisp_restore_message);
  lisp_c_define_gsubr("with-temp-message", 2, 0, 0, lisp_with_temp_message);
}
