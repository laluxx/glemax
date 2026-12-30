#include "event_loop.h"
#include "hooks.h"
#include "modeline.h"
#include "frame.h"
#include "text_input.h"
#include "lisp.h"
#include "faces.h"
#include "minibuf.h"
#include "glemax.h"
#include "window.h"
#include <GLFW/glfw3.h>
#include "lisp.h"

Frame *selected_frame = NULL;

// Ring of live frames; NULL when none.  frame_ring is the most recently
// created frame, matching the head of Emacs's frame-list.
static Frame *frame_ring = NULL;
static int    live_frames_ = 0;
static uint64_t next_frame_number = 1;
static Lisp frame_type = NULL;

static void init_frame_type(const char *name) {
    frame_type = lisp_from_utf8_symbol(name);
    lisp_gc_protect_object(frame_type);
}

static Lisp get_or_make_frame_object(Frame *frame) {
    return frame ? lisp_intern_host_ref("frame", frame,
                                       frame->foreign_generation)
                 : lisp_own(LISP_NIL);
}

static Frame *lisp_to_frame(Lisp object) {
    return lisp_foreign_object_ref(object, 0);
}

Lisp frame_p(Lisp object) {
    return lisp_from_bool(LISP_IS_A_P(object, frame_type));
}

static bool frame_live_object_p(Lisp object) {
    if (!LISP_IS_A_P(object, frame_type)) return false;
    return foreign_lifetime_is_live(lisp_foreign_object_ref(object, 0),
                                    (uint64_t)(uintptr_t)lisp_foreign_object_ref(object, 1));
}

static void forget_frame_object(Frame *frame) {
    if (frame) foreign_lifetime_unregister(frame, frame->foreign_generation);
}

/* Unwrap a frame foreign object, defaulting to the selected frame when the
 * argument is omitted. */
static Frame *frame_arg(const char *subr, int argno, Lisp obj) {
    /* Monad's optional-argument ABI materializes an omitted argument as
     * False.  Treat both that value and an unbound argument as Emacs's
     * default selected frame. */
    if (LISP_UNBOUND_P(obj) || lisp_is_false(obj)) return selected_frame;
    if (!lisp_is_true(frame_p(obj))) lisp_wrong_type_arg(subr, argno, obj);
    return lisp_to_frame(obj);
}

Frame* create_frame(int x, int y, int width, int height) {
    Frame *frame = calloc(1, sizeof(Frame));
    if (!frame) return NULL;
    frame->number = next_frame_number++;
    frame->foreign_generation = foreign_lifetime_register(frame);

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

    /* Every destruction path, including failed make-frame startup, must
     * invalidate Scheme handles before the allocation can be reused. */
    forget_frame_object(frame);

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
    free(frame->title);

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
        text_input_attach(obs_window_glfw(frame->oswin));
    }

    wm_init(&frame->wm,
            get_buffer_create("*scratch*"), get_buffer_create(" *Minibuf-0*"),
            0, 0, frame->width, frame->height, frame->line_height);

    if (!batch_mode && frame->oswin &&
        !lisp_get_bool("frame-resize-pixelwise", false)) {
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

uint64_t frame_number(const Frame *frame) {
    return frame ? frame->number : 0;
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

    bool resize_pixelwise = lisp_get_bool("frame-resize-pixelwise", false);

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


// Lisp

static Lisp lisp_debug_print_frame(Lisp frame_obj) {
    Frame *frame = frame_arg("debug-print-frame", 1, frame_obj);

    if (!frame) return LISP_NIL;

    debug_print_frame(frame);
    return LISP_UNSPECIFIED;
}

static Lisp lisp_set_frame_position(Lisp frame_obj, Lisp x_lisp, Lisp y_lisp) {
    Frame *frame = frame_arg("set-frame-position", 1, frame_obj);

    if (!frame) return LISP_NIL;

    int x = lisp_to_int(x_lisp);
    int y = lisp_to_int(y_lisp);
    set_frame_position(frame, x, y);
    return LISP_T;
}

static Lisp lisp_selected_frame(void) {
    return get_or_make_frame_object(selected_frame);
}

static Lisp lisp_frame_focused_p(Lisp frame_obj) {
    Frame *frame = frame_arg("frame-focused?", 1, frame_obj);

    if (!frame) return LISP_NIL;
    return lisp_from_bool(frame->focused);
}

static Lisp lisp_frame_char_height(Lisp frame_obj) {
    Frame *frame = frame_arg("frame-char-height", 1, frame_obj);

    if (!frame) return LISP_NIL;

    return lisp_from_size_t(frame_char_height(frame));
}

static Lisp lisp_frame_char_width(Lisp frame_obj) {
    Frame *frame = frame_arg("frame-char-width", 1, frame_obj);

    if (!frame) return LISP_NIL;

    return lisp_from_size_t(frame_char_width(frame));
}

// ─── Frame commands ──────────────────────────────────────────────────────────

static Lisp lisp_make_frame(Lisp params) {
    (void)params;  // Emacs accepts an alist of frame parameters; ignored here

    Frame *frame = make_frame();
    if (!frame) return LISP_NIL;

    // Emacs selects the new frame.
    select_frame(frame);

    Lisp frame_obj = get_or_make_frame_object(frame);
    run_hook1("after-make-frame-functions", frame_obj);
    return frame_obj;
}

// User-level frame deletion: refuses the last frame, reselects when needed,
// runs delete-frame-functions while the frame is still alive.  Returns false
// when the sole-frame guard fired.
bool delete_frame(Frame *frame) {
    if (!frame || live_frame_count() <= 1) return false;

    // Emacs selects another frame when deleting the selected one.
    if (frame == selected_frame) select_frame(frame_next(frame));
    run_hook1("delete-frame-functions", get_or_make_frame_object(frame));
    destroy_frame(frame);
    return true;
}

static Lisp lisp_delete_frame(Lisp frame_obj) {
    Frame *frame = frame_arg("delete-frame", 1, frame_obj);

    if (live_frame_count() <= 1)
        lisp_error(lisp_from_utf8_symbol("error"), "delete-frame",
                  "Attempt to delete the sole frame", LISP_NIL, LISP_NIL);

    delete_frame(frame);
    return LISP_UNSPECIFIED;
}

static Lisp lisp_delete_other_frames(Lisp frame_obj) {
    Frame *keep = frame_arg("delete-other-frames", 1, frame_obj);

    select_frame(keep);
    while (live_frame_count() > 1) {
        Frame *victim = frame_next(selected_frame);
        if (victim == selected_frame) break;
        destroy_frame(victim);
    }
    return LISP_UNSPECIFIED;
}

static Lisp lisp_other_frame(void) {
    select_frame(frame_next(selected_frame));
    return LISP_UNSPECIFIED;
}

static Lisp lisp_next_frame(Lisp frame_obj) {
    Frame *frame = frame_arg("next-frame", 1, frame_obj);
    Frame *target = frame_next(frame);
    select_frame(target);
    return get_or_make_frame_object(target);
}

static Lisp lisp_previous_frame(Lisp frame_obj) {
    Frame *frame = frame_arg("previous-frame", 1, frame_obj);
    Frame *target = frame_prev(frame);
    select_frame(target);
    return get_or_make_frame_object(target);
}

static Lisp lisp_select_frame(Lisp frame_obj) {
    Frame *frame = frame_arg("select-frame", 1, frame_obj);
    select_frame(frame);
    return get_or_make_frame_object(frame);
}

static Lisp lisp_frame_list(void) {
    Lisp list = LISP_NIL;

    // Visit the ring from the tail forward and cons each frame, so the
    // finished list starts at the head: frame-list is most-recently-selected
    // first, like Emacs.
    if (frame_ring) {
        Frame *tail = frame_ring->prev_frame;
        Frame *f = tail;
        do {
            list = lisp_cons(get_or_make_frame_object(f), list);
            f = f->next_frame;
        } while (f != tail);
    }
    return list;
}

static Lisp lisp_framep(Lisp obj) {
    return frame_p(obj);
}

static Lisp lisp_frame_live_p(Lisp obj) {
    return lisp_from_bool(frame_live_object_p(obj));
}

static Lisp lisp_frame_visible_p(Lisp frame_obj) {
    Frame *frame = frame_arg("frame-visible-p", 1, frame_obj);
    if (batch_mode) return lisp_from_bool(frame == selected_frame);
    return lisp_from_bool(frame && frame->oswin &&
                         !obs_window_should_close(frame->oswin));
}

static Lisp lisp_frame_selected_window(Lisp frame_obj) {
    Frame *frame = frame_arg("frame-selected-window", 1, frame_obj);
    return get_or_make_window_object(frame->wm.selected);
}

static Lisp lisp_window_frame(Lisp window_obj) {
    Window *win = window_arg("window-frame", 1, window_obj);
    return get_or_make_frame_object(frame_of_window(win));
}

// Emacs frame-parameters: width and height in text columns and lines,
// left/top in pixels (nil in batch, where there is no OS window position).
static Lisp frame_parameter_alist(Frame *frame) {
    int cols = (frame->width - (int)(frame->left_fringe_width + frame->right_fringe_width))
               / frame->column_width;
    int lines = frame->height / frame->line_height;

    Lisp left  = batch_mode ? LISP_NIL : lisp_from_int(frame->x);
    Lisp top   = batch_mode ? LISP_NIL : lisp_from_int(frame->y);

    Lisp alist = LISP_NIL;
    alist = lisp_acons(lisp_from_utf8_symbol("width"),  lisp_from_int(cols), alist);
    alist = lisp_acons(lisp_from_utf8_symbol("height"), lisp_from_int(lines), alist);
    alist = lisp_acons(lisp_from_utf8_symbol("left"),   left, alist);
    alist = lisp_acons(lisp_from_utf8_symbol("top"),    top, alist);
    return alist;
}

static Lisp lisp_frame_parameters(Lisp frame_obj) {
    Frame *frame = frame_arg("frame-parameters", 1, frame_obj);
    return frame_parameter_alist(frame);
}

static Lisp lisp_frame_parameter(Lisp frame_obj, Lisp param) {
    Frame *frame = frame_arg("frame-parameter", 1, frame_obj);
    if (!lisp_is_symbol(param)) lisp_wrong_type_arg("frame-parameter", 2, param);

    Lisp alist = frame_parameter_alist(frame);
    Lisp entry = lisp_assq(param, alist);
    return lisp_is_true(entry) ? lisp_cdr(entry) : LISP_NIL;
}

/* FRAME-OR-WINDOW: a window stands for its frame */
static Frame *frame_or_window_arg(const char *subr, Lisp obj) {
    return obj && lisp_is_true(window_p(obj))
               ? frame_of_window(window_arg(subr, 1, obj))
               : frame_arg(subr, 1, obj);
}

static Lisp lisp_frame_root_window(Lisp frame_obj) {
    Frame *frame = frame_or_window_arg("frame-root-window", frame_obj);
    return get_or_make_window_object(frame->wm.root);
}

static Lisp lisp_raise_frame(Lisp frame_obj) {
    Frame *frame = frame_arg("raise-frame", 1, frame_obj);
    // The selected frame is the one on screen, so raising and selecting are
    // the same act while the engine shows a single OS window.
    select_frame(frame);
    return LISP_UNSPECIFIED;
}

static Lisp lisp_set_frame_selected_window(Lisp frame_obj, Lisp window_obj) {
    Frame *frame = frame_arg("set-frame-selected-window", 1, frame_obj);
    Window *win = window_arg("set-frame-selected-window", 2, window_obj);

    if (frame_of_window(win) != frame)
        lisp_error(lisp_from_utf8_symbol("error"), "set-frame-selected-window",
                  "Window is not on the given frame", LISP_NIL, LISP_NIL);

    if (win == frame->wm.selected) return LISP_UNSPECIFIED;

    if (frame == selected_frame)
        selected_frame->wm.selected->point = current_buffer->pt;

    frame->wm.selected->is_selected = false;
    frame->wm.selected = win;
    win->is_selected = true;

    if (frame == selected_frame) {
        set_buffer(win->buffer);
        current_buffer->pt = win->point;
    }
    return LISP_UNSPECIFIED;
}

/* (set-frame-size FRAME WIDTH HEIGHT &optional PIXELWISE), as in Emacs, or
 * (set-frame-size WIDTH HEIGHT &optional FRAME) */
static Lisp lisp_set_frame_size(Lisp first, Lisp second, Lisp third,
                                Lisp pixelwise) {
    bool frame_last = lisp_is_integer(first);
    Frame *frame = frame_last ? frame_arg("set-frame-size", 3, third)
                              : frame_arg("set-frame-size", 1, first);
    Lisp width_lisp = frame_last ? first : second;
    Lisp height_lisp = frame_last ? second : third;
    if (!lisp_is_integer(width_lisp) || !lisp_is_integer(height_lisp))
        lisp_wrong_type_arg("set-frame-size", 2,
                            lisp_is_integer(width_lisp) ? height_lisp : width_lisp);
    int width = lisp_to_int(width_lisp), height = lisp_to_int(height_lisp);
    if (width < 1 || height < 1)
        lisp_out_of_range("set-frame-size", width < 1 ? width_lisp : height_lisp);

    // Resize this frame's own native window; its callback will recompute only
    // that frame's layout.
    if (!batch_mode && frame->oswin) {
        bool pixels = !frame_last && !LISP_UNBOUND_P(pixelwise) &&
                      lisp_is_true(pixelwise);
        width = pixels ? width : width * frame->column_width;
        height = pixels ? height : height * frame->line_height;
        setWindowSize(obs_window_glfw(frame->oswin),
                      width + (int)(frame->left_fringe_width +
                                    frame->right_fringe_width),
                      height);
    }
    return LISP_UNSPECIFIED;
}

/* (frame--set-state STATE [FRAME]): `fullscreen', `maximized', `iconified', or
 * nil for none of them.  Returns the state it had. */
static Lisp lisp_set_frame_state(Lisp state, Lisp frame_obj) {
    Frame *frame = frame_arg("frame--set-state", 2, frame_obj);
    if (batch_mode || !frame->oswin) return lisp_own(LISP_NIL);
    GLFWwindow *window = obs_window_glfw(frame->oswin);
    const char *name = lisp_is_symbol(state) ? lisp_symbol_name(state) : "";
    bool fullscreen = glfwGetWindowMonitor(window) != NULL;
    bool maximized = glfwGetWindowAttrib(window, GLFW_MAXIMIZED);
    if (strcmp(name, "iconified") == 0) {
        glfwIconifyWindow(window);
        return lisp_own(LISP_NIL);
    }
    if (strcmp(name, "fullscreen") == 0 && !fullscreen) {
        GLFWmonitor *monitor = glfwGetPrimaryMonitor();
        const GLFWvidmode *mode = monitor ? glfwGetVideoMode(monitor) : NULL;
        if (mode) {
            glfwGetWindowPos(window, &frame->restore_x, &frame->restore_y);
            glfwGetWindowSize(window, &frame->restore_width, &frame->restore_height);
            glfwSetWindowMonitor(window, monitor, 0, 0, mode->width, mode->height,
                                 mode->refreshRate);
        }
    } else if (fullscreen && strcmp(name, "fullscreen") != 0) {
        glfwSetWindowMonitor(window, NULL, frame->restore_x, frame->restore_y,
                             frame->restore_width, frame->restore_height, 0);
    }
    if (strcmp(name, "maximized") == 0) glfwMaximizeWindow(window);
    else if (maximized && !*name) glfwRestoreWindow(window);
    return fullscreen  ? lisp_from_utf8_symbol("fullscreen")
           : maximized ? lisp_from_utf8_symbol("maximized")
                       : lisp_own(LISP_NIL);
}

/* (frame--state [FRAME]): `fullscreen', `maximized' or nil. */
static Lisp lisp_frame_state(Lisp frame_obj) {
    Frame *frame = frame_arg("frame--state", 1, frame_obj);
    if (batch_mode || !frame->oswin) return lisp_own(LISP_NIL);
    GLFWwindow *window = obs_window_glfw(frame->oswin);
    if (glfwGetWindowMonitor(window)) return lisp_from_utf8_symbol("fullscreen");
    if (glfwGetWindowAttrib(window, GLFW_MAXIMIZED))
        return lisp_from_utf8_symbol("maximized");
    return lisp_own(LISP_NIL);
}

void init_frame_bindings(void) {
    init_frame_type("frame");
    lisp_c_define_gsubr("frame--set-state", 1, 1, 0, lisp_set_frame_state);
    lisp_c_define_gsubr("frame--state", 0, 1, 0, lisp_frame_state);

    lisp_c_define_gsubr("frame?",             1, 0, 0, frame_p);
    lisp_c_define_gsubr("selected-frame",     0, 0, 0, lisp_selected_frame);
    lisp_c_define_gsubr("frame-focused?",     0, 1, 0, lisp_frame_focused_p);
    lisp_c_define_gsubr("set-frame-position", 2, 1, 0, lisp_set_frame_position);
    lisp_c_define_gsubr("frame-char-height",  0, 1, 0, lisp_frame_char_height);
    lisp_c_define_gsubr("frame-char-width",   0, 1, 0, lisp_frame_char_width);
    lisp_c_define_gsubr("debug-print-frame",  0, 1, 0, lisp_debug_print_frame);

    lisp_c_define_gsubr("make-frame",             0, 1, 0, lisp_make_frame);
    lisp_c_define_gsubr("make-frame-command",     0, 0, 0, lisp_make_frame);
    lisp_c_define_gsubr("delete-frame",           0, 1, 0, lisp_delete_frame);
    lisp_c_define_gsubr("delete-other-frames",    0, 1, 0, lisp_delete_other_frames);
    lisp_c_define_gsubr("other-frame",            0, 0, 0, lisp_other_frame);
    lisp_c_define_gsubr("next-frame",             0, 1, 0, lisp_next_frame);
    lisp_c_define_gsubr("previous-frame",         0, 1, 0, lisp_previous_frame);
    lisp_c_define_gsubr("select-frame",           0, 1, 0, lisp_select_frame);
    lisp_c_define_gsubr("frame-list",             0, 0, 0, lisp_frame_list);
    lisp_c_define_gsubr("framep",                 1, 0, 0, lisp_framep);
    lisp_c_define_gsubr("frame-live-p",           1, 0, 0, lisp_frame_live_p);
    lisp_c_define_gsubr("frame-visible-p",        0, 1, 0, lisp_frame_visible_p);
    lisp_c_define_gsubr("frame-selected-window",  0, 1, 0, lisp_frame_selected_window);
    lisp_c_define_gsubr("window-frame",           0, 1, 0, lisp_window_frame);
    lisp_c_define_gsubr("frame-parameters",       0, 1, 0, lisp_frame_parameters);
    lisp_c_define_gsubr("frame-parameter",        2, 0, 0, lisp_frame_parameter);
    lisp_c_define_gsubr("frame-root-window",      0, 1, 0, lisp_frame_root_window);
    lisp_c_define_gsubr("raise-frame",            0, 1, 0, lisp_raise_frame);
    lisp_c_define_gsubr("set-frame-selected-window", 2, 0, 0, lisp_set_frame_selected_window);
    lisp_c_define_gsubr("set-frame-size",         2, 2, 0, lisp_set_frame_size);

    // Interactive commands: visible to M-x, runnable from keybindings.
    finish_command("make-frame-command", "", "Make a new frame, displaying the current buffer in one window, and select it.");
    finish_command("delete-frame", "", "Delete FRAME (defaults to the selected frame).\nAnother frame is selected if FRAME was the selected one; the\nlast live frame cannot be deleted.");
    finish_command("delete-other-frames", "", "Delete all frames except FRAME (defaults to the selected frame).");
    finish_command("other-frame", "", "Select the next frame in the frame cycle, most recently selected first.");
    finish_command("next-frame", "", "Select the next frame in the frame cycle, most recently selected first.");
    finish_command("previous-frame", "", "Select the previous frame in the frame cycle.");
    finish_command("raise-frame", "", "Bring FRAME to the front; with the engine's single OS window this\nselects the frame, making it the visible one.");
}

void frame_update_title(Frame *frame) {
  double now = getTime();
  Window *window = frame->wm.selected;
  if (frame->title && now - frame->title_time < 0.1) {
    redraw_at(frame->title_time + 0.1); // Changes in between are not seen
    return;
  }
  if (!window || is_minibuffer_window(window))
    return;
  frame->title_time = now;
  Lisp format = lisp_lookup("frame-title-format", NULL);
  char *title = mode_line_string(window, format);
  lisp_drop(&format);
  if (!title || (frame->title && strcmp(title, frame->title) == 0)) {
    free(title);
    return;
  }
  free(frame->title);
  frame->title = title;
  glfwSetWindowTitle(obs_window_glfw(frame->oswin), title);
}
