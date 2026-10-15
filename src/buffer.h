#pragma once
#include "marker.h"
#include "obsidian.h"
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
  Region region;
  /* TextProp *props; */
  /* IntervalTree intervals; */
  TextPropStore props;
  Lisp local_var_alist;      // Alist of (SYMBOL . VALUE) pairs
  Lisp active_minor_modes;   // List of active minor mode symbols
  KeyChordMap *keymap;       // Buffer-local keymap (can be NULL)
  Lisp keymap_owner;         // Protected Scheme keymap object, if any
  TreeSitterState *ts_state; // (NULL if not using tree-sitter)
  bool rainbow_delimiters_enabled;
  UndoState *undo_state; // Undo information for this buffer
  Marker *markers;       // intrusive list of moving markers
  unsigned edit_transaction_depth;
  bool edit_transaction_changed;
  bool read_only;
  bool modified;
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
  FaceShaderEditEvent *shader_insert_event;
  FaceShaderEditEvent *shader_delete_event;
} Buffer;

extern Buffer *all_buffers;
extern Buffer *current_buffer;

// Keymap functions
KeyChordMap *make_sparse_keymap(void);
void use_local_map(KeyChordMap *local_map, Buffer *buf);
KeyChordMap *current_local_map(Buffer *buf);
KeyChordMap *current_global_map(void);

extern bool argument_manually_set;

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

void wrap_cache_invalidate(Buffer *buf);
void wrap_cache_ensure(Buffer *buf, float window_width, float max_x);
size_t wrap_cache_visual_line_at(Buffer *buf, size_t char_pos);
size_t wrap_cache_line_start_at(Buffer *buf, size_t visual_line);

/// Buffer local variables

void init_buffer_locals(void);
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
void universal_argument();
void digit_argument();
void negative_argument();

int get_prefix_arg();
bool prefix_arg_is_set();
void set_prefix_arg(int value);
void clear_prefix_arg();
bool get_raw_prefix_arg();
void set_raw_prefix_arg(bool value);
void editor_prefix_arg_cache_update(Lisp symbol, Lisp value);
void editor_reset_prefix_arg_profile(void);
uint64_t editor_prefix_arg_fast_reads(void);

extern Lisp last_command;
extern Lisp last_command_event;
extern bool last_command_was_kill;

bool is_kill_command(Lisp proc);
bool is_kill_command_name(const char *name);
void kill_word();
void backward_kill_word();

#include "wm.h"
typedef struct Window Window;

bool is_pair(uint32_t left, uint32_t right);

/// Lisp
Lisp lisp_goto_char(Lisp pos);

/// Draw

void init_draw_cache(void);
void refresh_draw_config(void);
void profile_draw_config_hotpath(void);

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
