#pragma once

#include "buffer.h"

typedef struct HistoryState {
  Lisp history_var;     // The history variable symbol
  int current_position; // Current position in history (-1 = at prompt)
  char *original_input; // The input before browsing history
  struct HistoryState *next;
} HistoryState;

extern bool frame_resized_since_last_complete;

typedef enum {
  MINIBUFFER_COMPLETION_STANDARD,
  MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA,
  MINIBUFFER_COMPLETION_FUNCTION_MARGINALIA,
  MINIBUFFER_COMPLETION_EXPRESSION_MARGINALIA,
  MINIBUFFER_COMPLETION_LIBRARY_MARGINALIA,
  MINIBUFFER_COMPLETION_THEME_MARGINALIA,
  MINIBUFFER_COMPLETION_COMMAND_MARGINALIA,
  MINIBUFFER_COMPLETION_FILE_MARGINALIA,
  MINIBUFFER_COMPLETION_BUFFER_MARGINALIA,
  MINIBUFFER_COMPLETION_FACE_PREVIEW,
} MinibufferCompletionDisplay;

void add_to_history(Lisp caller_func, const char *value);
char *get_history_element(Lisp caller_func, int offset);
int get_history_position(Lisp caller_func);
void set_history_position(Lisp caller_func, int pos);

char *get_minibuffer_contents();

char *read_from_minibuffer(const char *prompt, const char *initial_contents,
                           Lisp hist);
char *read_from_minibuffer_internal(const char *prompt,
                                    const char *initial_contents, Lisp hist);
char *read_from_minibuffer_with_completion(const char *prompt,
                                           const char *initial_contents,
                                           Lisp collection, Lisp predicate,
                                           Lisp hist);
char *read_from_minibuffer_with_completion_display(
    const char *prompt, const char *initial_contents, Lisp collection,
    Lisp predicate, Lisp hist, MinibufferCompletionDisplay display);

char *get_current_message(void);
void restore_message(const char *saved);

void execute_extended_command(void);
void eval_expression(void);
void activate_minibuffer(void);
void deactivate_minibuffer(void);
void keyboard_quit(void);
void clear_minibuffer_message(void);

/* Show TEXT without logging it, then give a part of it a FACE. */
void echo_message(const char *text);
void echo_message_face(size_t start, size_t end, const char *face);
void minibuffer_complete(void);
void minibuffer_complete_and_exit(void);
/* Is what it reads Lisp, as for `M-:'? */
bool minibuffer_reads_expression(const Buffer *buffer);
bool minibuffer_vertico_mouse_select_at_point(void);
void init_minibuf_bindings(void);

/* Show a formatted message in the echo area and log it to *Messages*.
 * In batch mode messages go to stderr instead. */
void message(const char *format, ...);

/* Display TEXT and preserve one text property on both the echo area and
 * *Messages*.  This is the small primitive used by property-bearing help
 * prompts such as the text-scale repeat hint. */
void message_with_text_property(const char *text, Lisp prop, Lisp value);
void message_apply_text_property_range(size_t start, size_t end, Lisp prop,
                                       Lisp value);

/* Like message(), and set the frame's message expiry so the GUI clears it
 * after `seconds`. */
void message_for(double seconds, const char *format, ...);

void recursive_edit(void);
void exit_recursive_edit(void);
/* Whether completion candidates are listed under the input. */
bool minibuffer_shows_candidates(void);
/* Options for the next completing read: whether it may submit input that
 * matches no candidate, and the default value to offer first or NULL.  Call
 * with false and NULL once it is done. */
void minibuffer_set_read_options(bool accept_new_input,
                                 const char *default_value);

