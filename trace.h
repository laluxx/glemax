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
#define TRACE_LIST(X)                                                  \
    X(FRAME,        "frame")                                           \
    X(SETUP,        "cli_setup")                                       \
    X(BEGIN_FRAME,  "beginFrame")                                       \
    X(END_FRAME,    "endFrame")                                         \
    X(CLEAR_BG,     "clear_background")                                 \
    X(REFRESH_CFG,  "refresh_draw_config")                              \
    X(WM_DRAW,      "wm_draw")                                          \
    X(WINDOW_DRAW,  "draw_window")                                      \
    X(BUFFER_DRAW,  "draw_buffer")                                      \
    X(FACE_LOOKUP,  "face_for_id")                                      \
    X(FONT_LOOKUP,  "get_face_font")                                    \
    X(SCROLL,       "update_window_scroll")                             \
    X(SNAPSHOT,     "window_snapshot")                                  \
    X(LEAF_COLLECT, "collect_leaf_windows")                             \
    X(SPLIT,        "split_root")                                       \
    X(STATUS_LINE,  "draw_status_line")                                 \
    X(RULER,        "draw_ruler")                                       \
    X(FRINGE,       "draw_fringe")                                      \
    X(MODE_LINE,    "draw_modeline")                                    \
    X(MODELINE_FMT, "format_mode_line")                                \
    X(MSG_LINE,     "draw_message_line")                                \
    X(MINIBUF,      "minibuf_draw")                                     \
    X(FRAME_INIT,   "frame_init")                                       \
    X(FACE_REGEN,   "regenerate_faces")                                 \
    X(DRAW_CACHE,   "draw_cache")                                       \
    X(GLYPH,        "draw_glyph")                                       \
    X(DIVIDERS,     "draw_window_dividers")                             \
    X(TEXTPROP,     "get_text_property")                                \
    X(SCONFIG,      "scm_get_bool/global")                              \
    X(SET_WINDOW,   "set_window_point/update")                          \
    X(PRELUDE,      "draw_prelude/quads")                              \
    X(GLYPH_RUN,    "glyph run")                                        \
    X(BATCH_BUFS,   "batch_buffers")                                   \
    X(BATCH_FONTS,  "batch_fonts")                                      \
    X(BATCH_FRAME,  "batch_frame")                                      \
    X(BATCH_WM,     "batch_wm_init")                                    \
    X(BATCH_LISP,   "batch_lisp_init")                                  \
    X(BATCH_OPS,    "batch_ops")                                        \
    X(SCM_SUBR,     "load subr.scm")                                    \
    X(PRE_THEMES,   "preload_themes")                                   \
    X(PRE_LISP,     "preload_lisp")                                     \
    X(PRE_PROGMODE, "preload_progmodes")

typedef enum {
#define TRACE_ENUM(id, name) TRACE_##id,
    TRACE_LIST(TRACE_ENUM)
#undef TRACE_ENUM
    TRACE__COUNT
} TraceSlot;

typedef struct {
    TraceSlot slot;
    bool      active;
} TraceScope;

extern bool trace_enabled;

// Reads GLEMAX_TRACE / GLEMAX_TRACE_FILE. Installs SIGINT/SIGTERM handlers so
// a run terminated by `timeout` still reports. Call once at startup.
void trace_init(void);

// Writes the aggregated table. Safe to call more than once.
void trace_report(void);

// Advances the frame counter used to report per-frame averages.
void trace_frame_done(void);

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
#define TRACE_SCOPE(SLOT)                                                \
    TraceScope TRACE_UNIQUE(_tscope_) = { (SLOT), false };               \
    if (trace_enabled) TRACE_UNIQUE(_tscope_).active = trace_push(SLOT);  \
    TraceScope TRACE_UNIQUE(_tclean_)                                    \
        __attribute__((cleanup(trace_scope_exit)))                       \
        = TRACE_UNIQUE(_tscope_);

#endif
