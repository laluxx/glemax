#pragma once

#include <stdbool.h>
#include <stdint.h>
#include "wm.h"
#include "context.h"

typedef struct Frame {
    char *title; // What the title bar says, after `frame-title-format'
    double title_time;
    uint64_t number; // stable, monotonically assigned user-visible frame ID
    uint64_t foreign_generation; // stale Scheme wrappers are generation-checked
    int x;
    int y;
    int width;
    int height;
    bool focused;
  bool resized; // Since the last picture
    WindowManager wm;
    size_t left_fringe_width, right_fringe_width;
    // Canonical X unit.  Width of default font, in pixels.
    int column_width;
    // Canonical Y unit.  Height of a line, in pixels.
    int line_height;
    // Where the pointer is over a mode line: the window, or NULL, and the
    // offset of the highlighted span in its text.
    Window *mode_line_hover;
    size_t mode_line_hover_start;
    double message_expiry; // 0 means no expiry (used in message-for),
                           // each frame should have it's own.

    // Ring of live frames, in Emacs frame-list order (most recent first).
    // Every frame is registered by create_frame() and unregistered by
    // destroy_frame(); next_frame/prev_frame are only meaningful while the
    // frame is live.
    struct Frame *next_frame;
    struct Frame *prev_frame;

    // The OS window this frame renders into (GUI frames only; NULL in batch
    // mode).  The engine owns one swapchain per window — this is what makes
    // multiple frames simultaneously visible.
    ObsWindow *oswin;
    /* Where it was before it filled the screen */
    int restore_x, restore_y, restore_width, restore_height;
} Frame;

extern Frame *selected_frame;

Frame* create_frame(int x, int y, int width, int height);
void destroy_frame(Frame *frame);
void set_frame_position(Frame *frame, int x, int y);
void init_frame_bindings(void);
size_t frame_char_height(Frame *frame);
size_t frame_char_width(Frame *frame);
void update_frame_resize_mode(Frame *frame);

/* ── Multiple frames ───────────────────────────────────────────────────────
 *
 * Frames are editor objects like in Emacs: each has its own window tree and
 * minibuffer window, buffers are shared globally.  Every GUI frame owns one
 * Obsidian `ObsWindow`, so all live frames remain visible and are rendered in
 * one editor tick; selection changes logical focus without hiding other
 * frames.
 *
 * make_frame() inherits the selected frame's size, like Emacs.  Cycling
 * (frame_next/frame_prev) walks the ring; a lone frame cycles to itself,
 * matching Emacs next-frame. */

Frame *make_frame(void);
bool   delete_frame(Frame *frame);
void   select_frame(Frame *frame);
Frame *frame_next(Frame *frame);
Frame *frame_prev(Frame *frame);
Frame *frame_of_window(Window *win);
Frame *frame_from_oswin(ObsWindow *w);
Frame *frame_ring_head(void);   // most recently selected/created live frame
uint64_t frame_number(const Frame *frame);
int    live_frame_count(void);
/* Show `frame-title-format' for FRAME, which is being drawn. */
void frame_update_title(Frame *frame);
