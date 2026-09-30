#include "frame.h"
#include "lisp.h"
#include "faces.h"
#include "minibuf.h"
#include "glemax.h"
#include "window.h"
#include <libguile.h>

Frame *selected_frame = NULL;

// Ring of live frames; NULL when none.  frame_ring is the most recently
// created frame, matching the head of Emacs's frame-list.
static Frame *frame_ring = NULL;
static int    live_frames_ = 0;

DEFINE_FOREIGN_OBJECT(frame, Frame, get_or_make_frame_object, NULL)

/* Unwrap a frame foreign object, defaulting to the selected frame when the
 * argument is omitted. */
static Frame *frame_arg(const char *subr, int argno, SCM obj) {
    if (SCM_UNBNDP(obj)) return selected_frame;
    if (!scm_is_true(frame_p(obj))) scm_wrong_type_arg(subr, argno, obj);
    return scm_to_frame(obj);
}

Frame* create_frame(int x, int y, int width, int height) {
    Frame *frame = malloc(sizeof(Frame));
    if (!frame) return NULL;

    frame->x = x;
    frame->y = y;
    frame->width = width;
    frame->height = height;
    frame->focused = true;
    frame->left_fringe_width = 8;
    frame->right_fringe_width = 8;

    // Get default font metrics
    Face *default_face = get_face(FACE_DEFAULT);
    Font *default_font = get_face_font(default_face);
    frame->line_height = default_font->ascent + default_font->descent;

    Character *space = font_get_character(default_font, ' ');
    frame->column_width = space->ax;

    // CRITICAL: Initialize saved_config to prevent segfault
    frame->wm.saved_config.windows = NULL;
    frame->wm.saved_config.count = 0;
    frame->wm.minibuffer_active = false;
    frame->wm.previous_window = NULL;
    frame->wm.minibuffer_message_start = 0;

    frame->message_expiry = 0;
    frame->oswin = NULL;   // the GUI startup path binds the primary window

    // Join the ring of live frames (most recent first)
    if (!frame_ring) {
        frame->next_frame = frame->prev_frame = frame;
    } else {
        frame->next_frame = frame_ring;
        frame->prev_frame = frame_ring->prev_frame;
        frame_ring->prev_frame->next_frame = frame;
        frame_ring->prev_frame = frame;
    }
    frame_ring = frame;
    live_frames_++;

    return frame;
}

void destroy_frame(Frame *frame) {
    if (!frame) return;

    // Leave the ring first; a frame outside it must not be reachable by
    // frame_next() while its windows are being torn down.
    if (frame->next_frame) {
        if (live_frames_ == 1) {
            frame_ring = NULL;
        } else {
            frame->prev_frame->next_frame = frame->next_frame;
            frame->next_frame->prev_frame = frame->prev_frame;
            if (frame_ring == frame) frame_ring = frame->next_frame;
        }
        live_frames_--;
        frame->next_frame = frame->prev_frame = NULL;
    }

    // Tear the OS window down with the frame (batch frames have none).
    if (frame->oswin) {
        obs_window_destroy(frame->oswin);
        frame->oswin = NULL;
    }

    // Clean up window manager
    wm_cleanup(&frame->wm);

    // Free saved config if it exists
    if (frame->wm.saved_config.windows) {
        free_window_configuration(&frame->wm.saved_config);
    }

    free(frame);
}

Frame *make_frame(void) {
    // Emacs: a new frame inherits the selected frame's size and shows
    // *scratch*; buffers themselves are shared between frames.
    Frame *frame = create_frame(selected_frame->x, selected_frame->y,
                                selected_frame->width, selected_frame->height);
    if (!frame) return NULL;

    if (!batch_mode) {
        frame->oswin = obs_window_create(frame->width, frame->height, "Glemax");
        if (!frame->oswin) {
            destroy_frame(frame);
            return NULL;
        }
    }

    wm_init(&frame->wm,
            get_buffer_create("*scratch*"), get_buffer_create("minibuf"),
            0, 0, frame->width, frame->height, frame->line_height);

    if (!batch_mode && frame->oswin &&
        !scm_get_bool("frame-resize-pixelwise", false)) {
        obs_window_set_resize_increments(frame->oswin,
                                         frame->column_width,
                                         frame->line_height,
                                         frame->left_fringe_width +
                                             frame->right_fringe_width +
                                             frame->column_width,
                                         frame->line_height);
    }
    return frame;
}

void select_frame(Frame *frame) {
    if (!frame || frame == selected_frame) return;

    // Park point in the outgoing frame's selected window, exactly like
    // window switching does.
    selected_frame->wm.selected->point = current_buffer->pt;

    // Emacs's frame-list is most-recently-selected first and next-frame
    // cycles in that order; keep the ring in step by moving the frame to
    // its head.
    if (frame_ring != frame) {
        frame->prev_frame->next_frame = frame->next_frame;
        frame->next_frame->prev_frame = frame->prev_frame;
        frame->next_frame = frame_ring;
        frame->prev_frame = frame_ring->prev_frame;
        frame_ring->prev_frame->next_frame = frame;
        frame_ring->prev_frame = frame;
        frame_ring = frame;
    }

    selected_frame->wm.selected->is_selected = false;
    selected_frame = frame;
    frame->wm.selected->is_selected = true;

    set_buffer(frame->wm.selected->buffer);
    current_buffer->pt = frame->wm.selected->point;

    // Each frame renders into its own OS window: selecting a frame updates
    // the engine's legacy current-window alias and gives that window focus.
    if (!batch_mode && frame->oswin) {
        obs_window_set_current(frame->oswin);
        obs_window_focus(frame->oswin);
    }
}

Frame *frame_next(Frame *frame) {
    if (!frame || !frame->next_frame) return frame;
    return frame->next_frame;
}

Frame *frame_prev(Frame *frame) {
    if (!frame || !frame->prev_frame) return frame;
    return frame->prev_frame;
}

static bool window_in_tree(Window *node, Window *win);

Frame *frame_of_window(Window *win) {
    if (!win) return selected_frame;

    // Windows do not back-link to their frame, and there are only ever a
    // handful of frames, so search each frame's tree.
    for (Frame *f = frame_ring; f; ) {
        if (win == f->wm.minibuffer_window) return f;
        if (window_in_tree(f->wm.root, win)) return f;
        f = f->next_frame;
        if (f == frame_ring) break;
    }
    return selected_frame;
}

Frame *frame_from_oswin(ObsWindow *w) {
    if (!w) return selected_frame;
    Frame *f = frame_ring;
    if (f) {
        do {
            if (f->oswin == w) return f;
            f = f->next_frame;
        } while (f != frame_ring);
    }
    return NULL;
}

Frame *frame_ring_head(void) {
    return frame_ring;
}

static bool window_in_tree(Window *node, Window *win) {
    if (!node) return false;
    if (node == win) return true;
    if (is_leaf_window(node)) return false;
    return window_in_tree(node->left, win) || window_in_tree(node->right, win);
}

int live_frame_count(void) {
    return live_frames_;
}

void update_frame_resize_mode(Frame *frame) {
    if (!frame) return;

    bool resize_pixelwise = scm_get_bool("frame-resize-pixelwise", false);

    if (resize_pixelwise) {
        // Pixelwise: set increments to 1
        obs_window_set_resize_increments(frame->oswin, 1, 1, 0, 0);
    } else {
        // Charwise: use actual character dimensions
        obs_window_set_resize_increments(
            frame->oswin,
            frame->column_width,
            frame->line_height,
            frame->left_fringe_width + frame->right_fringe_width,
            0
        );
    }
}

// NOTE This won't work on Wayland (Future of Desktop btw)
void set_frame_position(Frame *frame, int x, int y) {
    frame->x = x;
    frame->y = y;
    if (!batch_mode && frame->oswin)
        setWindowPos(obs_window_glfw(frame->oswin), x, y);
}

static void debug_print_frame(Frame *frame) {
    printf("Frame {\n");
    printf("  x:       %d\n", frame->x);
    printf("  y:       %d\n", frame->y);
    printf("  width:   %d\n", frame->width);
    printf("  height:  %d\n", frame->height);
    printf("  focused: %s\n", frame->focused ? "true" : "false");
    printf("}\n");
}

size_t frame_char_height(Frame *frame) {
    return frame->line_height;
}

size_t frame_char_width(Frame *frame) {
    return frame->column_width;
}


// SCM

static SCM scm_debug_print_frame(SCM frame_obj) {
    Frame *frame = frame_arg("debug-print-frame", 1, frame_obj);

    if (!frame) return SCM_BOOL_F;

    debug_print_frame(frame);
    return SCM_UNSPECIFIED;
}

static SCM scm_set_frame_position(SCM frame_obj, SCM x_scm, SCM y_scm) {
    Frame *frame = frame_arg("set-frame-position", 1, frame_obj);

    if (!frame) return SCM_BOOL_F;

    int x = scm_to_int(x_scm);
    int y = scm_to_int(y_scm);
    set_frame_position(frame, x, y);
    return SCM_BOOL_T;
}

static SCM scm_selected_frame(void) {
    return get_or_make_frame_object(selected_frame);
}

static SCM scm_frame_focused_p(SCM frame_obj) {
    Frame *frame = frame_arg("frame-focused?", 1, frame_obj);

    if (!frame) return SCM_BOOL_F;
    return scm_from_bool(frame->focused);
}

static SCM scm_frame_char_height(SCM frame_obj) {
    Frame *frame = frame_arg("frame-char-height", 1, frame_obj);

    if (!frame) return SCM_BOOL_F;

    return scm_from_size_t(frame_char_height(frame));
}

static SCM scm_frame_char_width(SCM frame_obj) {
    Frame *frame = frame_arg("frame-char-width", 1, frame_obj);

    if (!frame) return SCM_BOOL_F;

    return scm_from_size_t(frame_char_width(frame));
}

// ─── Frame commands ──────────────────────────────────────────────────────────

static SCM scm_make_frame(SCM params) {
    (void)params;  // Emacs accepts an alist of frame parameters; ignored here

    Frame *frame = make_frame();
    if (!frame) return SCM_BOOL_F;

    // Emacs selects the new frame.
    select_frame(frame);

    SCM frame_obj = get_or_make_frame_object(frame);
    run_scheme_hook1("after-make-frame-functions", frame_obj);
    return frame_obj;
}

// User-level frame deletion: refuses the last frame, reselects when needed,
// runs delete-frame-functions while the frame is still alive.  Returns false
// when the sole-frame guard fired.
bool delete_frame(Frame *frame) {
    if (!frame || live_frame_count() <= 1) return false;

    // Emacs selects another frame when deleting the selected one.
    if (frame == selected_frame) select_frame(frame_next(frame));
    run_scheme_hook1("delete-frame-functions", get_or_make_frame_object(frame));
    forget_frame_object(frame);
    destroy_frame(frame);
    return true;
}

static SCM scm_delete_frame(SCM frame_obj) {
    Frame *frame = frame_arg("delete-frame", 1, frame_obj);

    if (live_frame_count() <= 1)
        scm_error(scm_from_utf8_symbol("error"), "delete-frame",
                  "Attempt to delete the sole frame", SCM_EOL, SCM_BOOL_F);

    delete_frame(frame);
    return SCM_UNSPECIFIED;
}

static SCM scm_delete_other_frames(SCM frame_obj) {
    Frame *keep = frame_arg("delete-other-frames", 1, frame_obj);

    select_frame(keep);
    while (live_frame_count() > 1) {
        Frame *victim = frame_next(selected_frame);
        if (victim == selected_frame) break;
        destroy_frame(victim);
    }
    return SCM_UNSPECIFIED;
}

static SCM scm_other_frame(void) {
    select_frame(frame_next(selected_frame));
    return SCM_UNSPECIFIED;
}

static SCM scm_next_frame(SCM frame_obj) {
    Frame *frame = frame_arg("next-frame", 1, frame_obj);
    Frame *target = frame_next(frame);
    select_frame(target);
    return get_or_make_frame_object(target);
}

static SCM scm_previous_frame(SCM frame_obj) {
    Frame *frame = frame_arg("previous-frame", 1, frame_obj);
    Frame *target = frame_prev(frame);
    select_frame(target);
    return get_or_make_frame_object(target);
}

static SCM scm_select_frame(SCM frame_obj) {
    Frame *frame = frame_arg("select-frame", 1, frame_obj);
    select_frame(frame);
    return get_or_make_frame_object(frame);
}

static SCM scm_frame_list(void) {
    SCM list = SCM_EOL;

    // Visit the ring from the tail forward and cons each frame, so the
    // finished list starts at the head: frame-list is most-recently-selected
    // first, like Emacs.
    if (frame_ring) {
        Frame *tail = frame_ring->prev_frame;
        Frame *f = tail;
        do {
            list = scm_cons(get_or_make_frame_object(f), list);
            f = f->next_frame;
        } while (f != tail);
    }
    return list;
}

static SCM scm_framep(SCM obj) {
    if (!SCM_STRUCTP(obj)) return SCM_BOOL_F;
    return frame_p(obj);
}

static SCM scm_frame_live_p(SCM obj) {
    if (!SCM_STRUCTP(obj) || !scm_is_true(frame_p(obj)))
        return SCM_BOOL_F;

    Frame *frame = scm_to_frame(obj);
    if (live_frame_count() == 0) return SCM_BOOL_F;

    Frame *f = frame_ring;
    do {
        if (f == frame) return SCM_BOOL_T;
        f = f->next_frame;
    } while (f != frame_ring);
    return SCM_BOOL_F;
}

static SCM scm_frame_visible_p(SCM frame_obj) {
    Frame *frame = frame_arg("frame-visible-p", 1, frame_obj);
    if (batch_mode) return scm_from_bool(frame == selected_frame);
    return scm_from_bool(frame && frame->oswin &&
                         !obs_window_should_close(frame->oswin));
}

static SCM scm_frame_selected_window(SCM frame_obj) {
    Frame *frame = frame_arg("frame-selected-window", 1, frame_obj);
    return get_or_make_window_object(frame->wm.selected);
}

static SCM scm_window_frame(SCM window_obj) {
    Window *win = window_arg("window-frame", 1, window_obj);
    return get_or_make_frame_object(frame_of_window(win));
}

// Emacs frame-parameters: width and height in text columns and lines,
// left/top in pixels (nil in batch, where there is no OS window position).
static SCM frame_parameter_alist(Frame *frame) {
    int cols = (frame->width - (int)(frame->left_fringe_width + frame->right_fringe_width))
               / frame->column_width;
    int lines = frame->height / frame->line_height;

    SCM left  = batch_mode ? SCM_BOOL_F : scm_from_int(frame->x);
    SCM top   = batch_mode ? SCM_BOOL_F : scm_from_int(frame->y);

    SCM alist = SCM_EOL;
    alist = scm_acons(scm_from_utf8_symbol("width"),  scm_from_int(cols), alist);
    alist = scm_acons(scm_from_utf8_symbol("height"), scm_from_int(lines), alist);
    alist = scm_acons(scm_from_utf8_symbol("left"),   left, alist);
    alist = scm_acons(scm_from_utf8_symbol("top"),    top, alist);
    return alist;
}

static SCM scm_frame_parameters(SCM frame_obj) {
    Frame *frame = frame_arg("frame-parameters", 1, frame_obj);
    return frame_parameter_alist(frame);
}

static SCM scm_frame_parameter(SCM frame_obj, SCM param) {
    Frame *frame = frame_arg("frame-parameter", 1, frame_obj);
    if (!scm_is_symbol(param)) scm_wrong_type_arg("frame-parameter", 2, param);

    SCM alist = frame_parameter_alist(frame);
    SCM entry = scm_assq(param, alist);
    return scm_is_true(entry) ? scm_cdr(entry) : SCM_BOOL_F;
}

static SCM scm_frame_root_window(SCM frame_obj) {
    Frame *frame = frame_arg("frame-root-window", 1, frame_obj);
    return get_or_make_window_object(frame->wm.root);
}

static SCM scm_raise_frame(SCM frame_obj) {
    Frame *frame = frame_arg("raise-frame", 1, frame_obj);
    // The selected frame is the one on screen, so raising and selecting are
    // the same act while the engine shows a single OS window.
    select_frame(frame);
    return SCM_UNSPECIFIED;
}

static SCM scm_set_frame_selected_window(SCM frame_obj, SCM window_obj) {
    Frame *frame = frame_arg("set-frame-selected-window", 1, frame_obj);
    Window *win = window_arg("set-frame-selected-window", 2, window_obj);

    if (frame_of_window(win) != frame)
        scm_error(scm_from_utf8_symbol("error"), "set-frame-selected-window",
                  "Window is not on the given frame", SCM_EOL, SCM_BOOL_F);

    if (win == frame->wm.selected) return SCM_UNSPECIFIED;

    if (frame == selected_frame)
        selected_frame->wm.selected->point = current_buffer->pt;

    frame->wm.selected->is_selected = false;
    frame->wm.selected = win;
    win->is_selected = true;

    if (frame == selected_frame) {
        set_buffer(win->buffer);
        current_buffer->pt = win->point;
    }
    return SCM_UNSPECIFIED;
}

static SCM scm_set_frame_size(SCM cols_scm, SCM rows_scm, SCM frame_obj) {
    Frame *frame = frame_arg("set-frame-size", 3, frame_obj);
    int cols = scm_to_int(cols_scm);
    int rows = scm_to_int(rows_scm);
    if (cols < 1 || rows < 1)
        scm_out_of_range("set-frame-size", cols < 1 ? cols_scm : rows_scm);

    // Resize this frame's own native window; its callback will recompute only
    // that frame's layout.
    if (!batch_mode && frame->oswin) {
        int width  = cols * frame->column_width
                     + (int)(frame->left_fringe_width + frame->right_fringe_width);
        int height = rows * frame->line_height;
        setWindowSize(obs_window_glfw(frame->oswin), width, height);
    }
    return SCM_UNSPECIFIED;
}

void init_frame_bindings(void) {
    init_frame_type("frame");

    scm_c_define_gsubr("frame?",             1, 0, 0, frame_p);
    scm_c_define_gsubr("selected-frame",     0, 0, 0, scm_selected_frame);
    scm_c_define_gsubr("frame-focused?",     0, 1, 0, scm_frame_focused_p);
    scm_c_define_gsubr("set-frame-position", 2, 1, 0, scm_set_frame_position);
    scm_c_define_gsubr("frame-char-height",  0, 1, 0, scm_frame_char_height);
    scm_c_define_gsubr("frame-char-width",   0, 1, 0, scm_frame_char_width);
    scm_c_define_gsubr("debug-print-frame",  0, 1, 0, scm_debug_print_frame);

    scm_c_define_gsubr("make-frame",             0, 1, 0, scm_make_frame);
    scm_c_define_gsubr("make-frame-command",     0, 0, 0, scm_make_frame);
    scm_c_define_gsubr("delete-frame",           0, 1, 0, scm_delete_frame);
    scm_c_define_gsubr("delete-other-frames",    0, 1, 0, scm_delete_other_frames);
    scm_c_define_gsubr("other-frame",            0, 0, 0, scm_other_frame);
    scm_c_define_gsubr("next-frame",             0, 1, 0, scm_next_frame);
    scm_c_define_gsubr("previous-frame",         0, 1, 0, scm_previous_frame);
    scm_c_define_gsubr("select-frame",           0, 1, 0, scm_select_frame);
    scm_c_define_gsubr("frame-list",             0, 0, 0, scm_frame_list);
    scm_c_define_gsubr("framep",                 1, 0, 0, scm_framep);
    scm_c_define_gsubr("frame-live-p",           1, 0, 0, scm_frame_live_p);
    scm_c_define_gsubr("frame-visible-p",        0, 1, 0, scm_frame_visible_p);
    scm_c_define_gsubr("frame-selected-window",  0, 1, 0, scm_frame_selected_window);
    scm_c_define_gsubr("window-frame",           0, 1, 0, scm_window_frame);
    scm_c_define_gsubr("frame-parameters",       0, 1, 0, scm_frame_parameters);
    scm_c_define_gsubr("frame-parameter",        2, 0, 0, scm_frame_parameter);
    scm_c_define_gsubr("frame-root-window",      0, 1, 0, scm_frame_root_window);
    scm_c_define_gsubr("raise-frame",            0, 1, 0, scm_raise_frame);
    scm_c_define_gsubr("set-frame-selected-window", 2, 0, 0, scm_set_frame_selected_window);
    scm_c_define_gsubr("set-frame-size",         2, 1, 0, scm_set_frame_size);

    // Interactive commands: visible to M-x, runnable from keybindings.
    finish_command("make-frame-command", "", "Make a new frame, displaying the current buffer in one window, and select it.");
    finish_command("delete-frame", "", "Delete FRAME (defaults to the selected frame).\nAnother frame is selected if FRAME was the selected one; the\nlast live frame cannot be deleted.");
    finish_command("delete-other-frames", "", "Delete all frames except FRAME (defaults to the selected frame).");
    finish_command("other-frame", "", "Select the next frame in the frame cycle, most recently selected first.");
    finish_command("next-frame", "", "Select the next frame in the frame cycle, most recently selected first.");
    finish_command("previous-frame", "", "Select the previous frame in the frame cycle.");
    finish_command("raise-frame", "", "Bring FRAME to the front; with the engine's single OS window this\nselects the frame, making it the visible one.");
}
