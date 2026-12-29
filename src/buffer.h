#pragma once
#include "marker.h"
#include "prefix_arg.h"
#include "obsidian.h"
#include "overlay.h"
#include "rows.h"
#include "rope.h"
#include "textprop.h"
#include "treesit.h"
#include "undo.h"
#include <sys/types.h>

typedef struct {
  float x;
  float y;
  bool visible;
  bool selection_dragging;
  double last_blink;
  size_t blink_count;
} Cursor;

typedef struct {
  ssize_t mark;
  bool active;
  bool rectangle; // The columns between point and mark, of each line
} Region;

typedef struct {
  size_t *newline_positions; // char positions of every '\n'
  size_t count;              // number of newlines
  size_t capacity;
  bool valid;
  size_t last_line; // last line number returned
  size_t last_pos;  // char pos associated with last_line
} NewlineCache;

typedef struct {
  size_t *wrap_positions; // char positions where visual wraps occur
  size_t count;
  size_t capacity;
  bool valid;
  float cached_window_width;
  Font *cached_font;
  bool words; // Lines break after a space: `word-wrap'
  uint64_t serial; // Changes with the breaks
} WrapCache;

typedef struct FaceShaderEditEvent {
  size_t start;
  size_t count;
  size_t glyph_count;
  bool has_newline;
  uint32_t serial;
  double time;
  uint32_t *codepoints;
  int *face_ids;
  size_t glyph_capacity;
} FaceShaderEditEvent;

#define GLEMAX_FACE_SHADER_EVENT_DURATION 0.85

enum { MARK_RING_MAX = 16 };

typedef struct Buffer {
  uint64_t foreign_generation; // stale Scheme wrappers are generation-checked
  struct Buffer *next;         // Next buffer in circular list
  struct Buffer *prev;         // Previous buffer in circular list
  char *name;
  char *filename; // Full path to the file (NULL if no file)
  /* char *directory;     // Directory of the file or default-directory */
  rope_t *rope;
  Cursor cursor;
  size_t pt;
  size_t narrow_start, narrow_tail; // Characters hidden before and after
  float last_scrollx, last_scrolly; // of the window that last showed it
  uint64_t visited; // Larger the more recently it was used in a window
  Region region;
  Marker *mark_ring[MARK_RING_MAX]; // Newest first
  int mark_count;
  /* TextProp *props; */
  /* IntervalTree intervals; */
  TextPropStore props;
  OverlayList overlays;
  RowIndex rows;
  Lisp local_var_alist;      // Alist of (SYMBOL . VALUE) pairs
  Lisp active_minor_modes;   // List of active minor mode symbols
  KeyChordMap *keymap;       // Buffer-local keymap (can be NULL)
  Lisp keymap_owner;         // Protected Scheme keymap object, if any
  bool unfontified;          // Font Lock mode is off
  TreeSitterState *ts_state; // (NULL if not using tree-sitter)
  bool rainbow_delimiters_enabled;
  UndoState *undo_state; // Undo information for this buffer
  Marker *markers;       // intrusive list of moving markers
  unsigned edit_transaction_depth;
  bool edit_transaction_changed;
  bool read_only;
  int body_columns; // Show the text centred and this wide; 0: all the window
  bool overwrite; // Typing replaces text: overwrite-mode
  bool modified;
  bool backed_up;            // The file has been copied to FILE~
  struct timespec file_time; // When the visited file last changed
  uint64_t edit_serial;
  size_t temporary_goal_column;
  bool temporary_goal_column_valid;
  size_t temporary_goal_point;
  uint64_t temporary_goal_edit_serial;
  double line_move_visual_goal_x;
  bool line_move_visual_goal_x_valid;
  bool line_move_visual_goal_x_host_override;
  size_t last_edit_pos;
  size_t last_edit_insert_chars;
  size_t last_edit_delete_chars;
  NewlineCache newline_cache;
  WrapCache wrap_cache;
  struct Fontified *fontified; // NULL without Lisp functions that highlight
  FaceShaderEditEvent *shader_insert_event;
  FaceShaderEditEvent *shader_delete_event;
} Buffer;

extern Buffer *all_buffers;
extern Buffer *current_buffer;

/* BUFFER is what the user works with now. */
void buffer_note_visited(Buffer *buffer);

/* The accessible portion: all of the text unless narrowed. */
static inline size_t buffer_begin(const Buffer *buffer) {
  return buffer->narrow_start;
}
static inline size_t buffer_end(const Buffer *buffer) {
  return rope_char_length(buffer->rope) - buffer->narrow_tail;
}
static inline bool buffer_narrowed(const Buffer *buffer) {
  return buffer->narrow_start || buffer->narrow_tail;
}

// Keymap functions
KeyChordMap *make_sparse_keymap(void);
void use_local_map(KeyChordMap *local_map, Buffer *buf);
KeyChordMap *current_local_map(Buffer *buf);
KeyChordMap *current_global_map(void);


Buffer *buffer_create(const char *name);
void buffer_destroy(Buffer *buffer);
void buffer_shader_event_clear(FaceShaderEditEvent **event);
void buffer_reset_hotpath_profile(void);
uint64_t buffer_shader_insert_event_reuses(void);
void buffer_note_shader_insert_event_reuse(void);
void destroy_all_buffers(void);
Buffer *get_buffer(const char *name);
Buffer *get_buffer_create(const char *name);
void set_buffer(Buffer *buf);
void switch_to_buffer(Buffer *buf);
Buffer *other_buffer();
/* void kill_buffer(Buffer *buf); */
void do_kill_buffer(Buffer *buf);
void kill_buffer();
void kill_current_buffer();

void next_buffer();
void previous_buffer();

void set_point(size_t new_pt);
size_t goto_char(size_t pos);
void move_point(int delta);

/// Newline cache

void newline_cache_invalidate(Buffer *buf);
/* Apply a known rope edit without throwing away the line index.  This keeps
 * ordinary single-line typing incremental; the old invalidate API remains
 * for callers that do not have edit provenance. */
void newline_cache_apply_edit(Buffer *buf, size_t pos, size_t delete_chars,
                              const char *insert_text, size_t insert_bytes,
                              size_t insert_chars);
uint64_t newline_cache_fast_updates(void);
ptrdiff_t count_lines(Buffer *buf, size_t start, size_t end);
ptrdiff_t line_number_at_pos(Buffer *buf, size_t pos);
size_t line_at_char(Buffer *buf, size_t pos);
size_t next_line_at_char(Buffer *buf, size_t pos);
size_t buffer_line_count(Buffer *buf);

/* 0-based line primitives backing the helpers above (O(log n) via the cache) */
size_t line_index_at_pos(Buffer *buf, size_t pos);
size_t line_start_for_line(Buffer *buf, size_t line);

void newline_cache_ensure(Buffer *buf);
void wrap_cache_invalidate(Buffer *buf);
/* Follow an edit that the newline cache already knows of. */
void wrap_cache_apply_edit(Buffer *buf, size_t position, size_t deleted,
                           size_t inserted);
void wrap_cache_ensure(Buffer *buf, float window_width, float max_x);
size_t wrap_cache_visual_line_at(Buffer *buf, size_t char_pos);
size_t wrap_cache_line_start_at(Buffer *buf, size_t visual_line);
/* The first break after POSITION, or SIZE_MAX. */
size_t wrap_cache_next_break(const Buffer *buf, size_t position);

/// Buffer local variables

void init_buffer_locals(void);
/* Make Lisp variables show the current buffer's values.  Called whenever Lisp
 * is about to run or to continue. */
void buffer_locals_enter(void);
/* The same, also for variables defined since. */
void buffer_locals_refresh(void);
/* Make them show their defaults. */
void buffer_locals_unload(void);
void buffer_locals_forget(const Buffer *buffer);
bool is_automatically_buffer_local(Lisp symbol);
void mark_automatically_buffer_local(Lisp symbol);
void set_default(Lisp symbol, Lisp value);
Lisp default_value(Lisp symbol);
bool default_variable_p(Lisp symbol);
Lisp buffer_default_variables(void);
Lisp buffer_local_value(Lisp variable, Buffer *buf);
Lisp buffer_set(Lisp symbol, Lisp newval, Buffer *buf);
bool local_variable_p(Lisp symbol, Buffer *buf);
bool local_variable_if_set_p(Lisp symbol, Buffer *buf);
Lisp kill_local_variable(Lisp symbol, Buffer *buf);
void kill_all_local_variables(Buffer *buf);
Lisp buffer_local_variables(Buffer *buf);

/// Minor modes

void enable_minor_mode(Lisp mode_symbol, Buffer *buf);
void disable_minor_mode(Lisp mode_symbol, Buffer *buf);
bool minor_mode_active_p(Lisp mode_symbol, Buffer *buf);

/// ARG


extern Lisp last_command;
extern Lisp last_command_event;
extern bool last_command_was_kill;
extern bool killed_by_this_command;

void kill_word();
void backward_kill_word();

#include "wm.h"
typedef struct Window Window;


/// Lisp
Lisp lisp_goto_char(Lisp pos);
Lisp lisp_set_buffer(Lisp buffer_or_name);

/// Draw

void init_draw_cache(void);
void refresh_draw_config(void);
void profile_draw_config_hotpath(void);

/* The characters of BUFFER that WIN shows, wholly or in part. */
void window_visible_range(Window *win, Buffer *buffer, size_t *start,
                          size_t *end);
size_t find_start_position(Buffer *buffer, Window *win, float *out_start_y);
float measure_line_max_font_height(Buffer *buffer, size_t line_start,
                                   size_t line_end, float default_lh);
void draw_buffer(Buffer *buffer, Window *win, float start_x, float start_y);
void draw_cursor(Buffer *buffer, Window *win, float start_x, float start_y);
void reset_cursor_blink(Buffer *buffer);
void adjust_all_window_points_after_modification(size_t pos, int delta);

/* void append_to_buffer(Buffer *buf, const char *text, bool prepend_newline);
 */
void append_to_buffer(Buffer *target, size_t start, size_t end);

/* Strings in the `display' property, shown instead of the text. */
bool display_strings_present(Buffer *buffer);
const char *display_string_at(Buffer *buffer, size_t at, Font *font,
                              float *width);
