// Lightweight scoped performance tracing.
//
// Enabled at runtime (so release builds carry the instrumentation but pay
// almost nothing for it):
//
//     GLEMAX_TRACE=1 GLEMAX_TRACE_FILE=/tmp/t.log ./glemax
//
// Every TRACE_SCOPE() reports both inclusive and *self* time. Self time is the
// number to optimize: it excludes time spent in nested scopes. That matters
// here because draw_window() is recursive, so its inclusive time is counted
// once per ancestor and badly overstates its real cost.
//
// A report is written on normal exit and on SIGINT/SIGTERM, so a run killed by
// `timeout` still produces numbers.
//
// Slot ids come from a single X-macro list, so adding a scope is one line.

#ifndef GLEMAX_TRACE_H
#define GLEMAX_TRACE_H

#include <stdbool.h>
#include <stdint.h>

// X(id, human readable name)
#define TRACE_LIST(X)                                                          \
  X(FRAME, "frame")                                                            \
  X(SETUP, "cli_setup")                                                        \
  X(BEGIN_FRAME, "beginFrame")                                                 \
  X(END_FRAME, "endFrame")                                                     \
  X(CLEAR_BG, "clear_background")                                              \
  X(REFRESH_CFG, "refresh_draw_config")                                        \
  X(WM_DRAW, "wm_draw")                                                        \
  X(WINDOW_DRAW, "draw_window")                                                \
  X(BUFFER_DRAW, "draw_buffer")                                                \
  X(REDISPLAY_PREP, "redisplay_prepare")                                       \
  X(RENDER_PLAN, "render_plan_prepare")                                        \
  X(RENDER_GLYPHS, "render_glyph_loop")                                        \
  X(LINE_METRICS, "line_metrics")                                              \
  X(DISPLAY_SCAN, "display_property_scan")                                     \
  X(FACE_LOOKUP, "face_for_id")                                                \
  X(FONT_LOOKUP, "get_face_font")                                              \
  X(SCROLL, "update_window_scroll")                                            \
  X(MOUSE_WHEEL, "mouse_wheel_callback")                                       \
  X(SCROLL_COMMAND, "scroll_command")                                          \
  X(SCROLL_CURSOR_SCAN, "scroll_cursor_scan")                                  \
  X(SCROLL_TOTAL_SCAN, "scroll_total_scan")                                    \
  X(SCROLL_TOP_SCAN, "scroll_top_scan")                                        \
  X(SCROLL_INDEX, "scroll_cached_metrics")                                     \
  X(WRAP_CACHE, "wrap_cache_ensure")                                           \
  X(SCROLL_FONT, "scroll_buffer_font_lookup")                                  \
  X(SCROLL_MODELINE, "scroll_modeline_visibility")                             \
  X(SCROLL_CONFIG, "scroll_context_configuration")                             \
  X(SCROLL_POINT, "scroll_point_adjustment")                                   \
  X(SNAPSHOT, "window_snapshot")                                               \
  X(LEAF_COLLECT, "collect_leaf_windows")                                      \
  X(SPLIT, "split_root")                                                       \
  X(STATUS_LINE, "draw_status_line")                                           \
  X(RULER, "draw_ruler")                                                       \
  X(FRINGE, "draw_fringe")                                                     \
  X(MODE_LINE, "draw_modeline")                                                \
  X(MODELINE_FMT, "format_mode_line")                                          \
  X(MSG_LINE, "draw_message_line")                                             \
  X(MINIBUF, "minibuf_draw")                                                   \
  X(FRAME_INIT, "frame_init")                                                  \
  X(FACE_REGEN, "regenerate_faces")                                            \
  X(DRAW_CACHE, "draw_cache")                                                  \
  X(GLYPH, "draw_glyph")                                                       \
  X(DIVIDERS, "draw_window_dividers")                                          \
  X(TEXTPROP, "get_text_property")                                             \
  X(TEXTPROP_FACE_QUERY, "textprop_face_query")                                \
  X(TEXTPROP_FACE_REMAP, "textprop_face_remap")                                \
  X(TEXTPROP_FACE_REMAP_LOOKUP, "textprop_face_remap_lookup")                  \
  X(TEXTPROP_FACE_REMAP_SCAN, "textprop_face_remap_scan")                      \
  X(SCONFIG, "lisp_get_bool/global")                                           \
  X(SET_WINDOW, "set_window_point/update")                                     \
  X(PRELUDE, "draw_prelude/quads")                                             \
  X(GLYPH_RUN, "glyph run")                                                    \
  X(BATCH_BUFS, "batch_buffers")                                               \
  X(BATCH_FONTS, "batch_fonts")                                                \
  X(BATCH_FRAME, "batch_frame")                                                \
  X(BATCH_WM, "batch_wm_init")                                                 \
  X(BATCH_LISP, "batch_lisp_init")                                             \
  X(BATCH_OPS, "batch_ops")                                                    \
  X(MONAD_SUBR, "load subr.mon")                                               \
  X(PRE_THEMES, "preload_themes")                                              \
  X(PRE_LISP, "preload_lisp")                                                  \
  X(PRE_PROGMODE, "preload_progmodes")                                         \
  X(KILL_PAYLOAD, "kill_payload")                                              \
  X(KILL_INSTALL, "kill_install")                                              \
  X(BUFFER_EDIT, "buffer_edit_replace")                                        \
  X(TREESIT_EDIT, "treesit_edit")                                              \
  X(TREESIT_POINT, "treesit_point_conversion")                                 \
  X(TREESIT_PARSE, "treesit_parse")                                            \
  X(TREESIT_PARSE_CORE, "treesit_parse_core")                                  \
  X(TREESIT_TREE_FREE, "treesit_old_tree_free")                                \
  X(TREESIT_CHANGED_RANGES, "treesit_changed_ranges")                          \
  X(TREESIT_INPUT_READ, "treesit_input_read")                                  \
  X(TREESIT_TREE_EDIT, "treesit_tree_edit")                                    \
  X(TREESIT_HIGHLIGHT, "treesit_incremental_highlight")                        \
  X(TREESIT_HIGHLIGHT_RANGE, "treesit_highlight_range")                        \
  X(TREESIT_DELIMITER, "treesit_delimiter_faces")                              \
  X(EDIT_UNDO, "edit_undo")                                                    \
  X(EDIT_VALIDATE, "edit_validate")                                            \
  X(EDIT_DELETE_CAPTURE, "edit_delete_capture")                                \
  X(EDIT_DELETE_CONVERT, "edit_delete_convert")                                \
  X(EDIT_DELETE_ALLOC, "edit_delete_alloc")                                    \
  X(EDIT_DELETE_COPY, "edit_delete_copy")                                      \
  X(EDIT_DELETE_SHADER_CAPTURE, "edit_delete_shader_capture")                  \
  X(EDIT_MARKERS, "edit_markers")                                              \
  X(EDIT_ROPE, "edit_rope")                                                    \
  X(EDIT_ROPE_DELETE, "edit_rope_delete")                                      \
  X(EDIT_ROPE_INSERT, "edit_rope_insert")                                      \
  X(EDIT_PROPERTIES, "edit_properties")                                        \
  X(EDIT_POSITIONS, "edit_positions")                                          \
  X(EDIT_CACHE, "edit_cache_invalidation")                                     \
  X(EDIT_CURSOR_BLINK, "edit_cursor_blink_reset")                              \
  X(EDIT_CURSOR_MODE_READ, "edit_cursor_mode_read")                            \
  X(EDIT_CURSOR_MODE_FALLBACK, "edit_cursor_mode_reflection_fallback")         \
  X(EDIT_CURSOR_CLOCK_READ, "edit_cursor_clock_read")                          \
  X(EDIT_STATE, "edit_state_update")                                           \
  X(EDIT_HOOK, "edit_after_change_hook")                                       \
  X(FIND_FILE, "find_file")                                                    \
  X(FILE_READ, "find_file_read")                                               \
  X(FILE_ROPE_INSERT, "find_file_rope_insert")                                 \
  X(FILE_FIND_HOOK, "find_file_hook")

typedef enum {
#define TRACE_ENUM(id, name) TRACE_##id,
  TRACE_LIST(TRACE_ENUM)
#undef TRACE_ENUM
      TRACE__COUNT
} TraceSlot;

typedef struct {
  TraceSlot slot;
  bool active;
} TraceScope;

typedef struct {
  uint64_t begin_fence_wait_ns;
  uint64_t geometry_upload_ns;
  uint64_t acquire_image_ns;
  uint64_t image_fence_wait_ns;
  uint64_t command_record_ns;
  uint64_t queue_submit_ns;
  uint64_t queue_present_ns;
  uint64_t vertex2d_data_bytes;
  uint64_t vertex2d_count;
} TraceEngineFrame;

extern bool glemax_trace_enabled;

// Reads GLEMAX_TRACE / GLEMAX_TRACE_FILE. Installs SIGINT/SIGTERM handlers so
// a run terminated by `timeout` still reports. Call once at startup.
void trace_init(void);

// Writes the aggregated table. Safe to call more than once.
void trace_report(void);

// Advances the frame counter used to report per-frame averages.
void trace_frame_done(void);
void trace_engine_frame(const TraceEngineFrame *frame);

#include <time.h>
// ~20ns via the vDSO. rdtsc is cheaper but is not serialized across cores: the
// thread can migrate mid-scope and yield a bogus delta, so it is not used here.
static inline uint64_t trace_now(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

// Not part of the public interface; called by the cleanup attribute below.
void trace_scope_exit(TraceScope *ts);
bool trace_push(TraceSlot slot);

#define TRACE_CAT2(a, b) a##b
#define TRACE_CAT(a, b) TRACE_CAT2(a, b)
#define TRACE_UNIQUE(base) TRACE_CAT(base, __LINE__)

// Records time for SLOT. Uses a cleanup attribute so every exit path --
// normal, early return, break -- is accounted for. When tracing is off this is
// one predictable branch.
#define TRACE_SCOPE(SLOT)                                                      \
  TraceScope TRACE_UNIQUE(_tscope_) = {(SLOT), false};                         \
  if (glemax_trace_enabled)                                                    \
    TRACE_UNIQUE(_tscope_).active = trace_push(SLOT);                          \
  TraceScope TRACE_UNIQUE(_tclean_)                                            \
      __attribute__((cleanup(trace_scope_exit))) = TRACE_UNIQUE(_tscope_);

#endif
