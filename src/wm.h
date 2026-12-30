#pragma once

#include "buffer.h"
#include "render_plan.h"
#include <cglm/types.h>
#include <stdbool.h>
#include <stdint.h>


typedef enum {
    SPLIT_NONE,       // Leaf window (no split)
    SPLIT_VERTICAL,   // Split left/right
    SPLIT_HORIZONTAL  // Split top/bottom
} SplitType;

#define MIN_WINDOW_SIZE 100.0f // TODO Emacs actually keep this in col

// Forward declaration
typedef struct Window Window;
enum { WINDOW_HISTORY = 16 };

struct Window {
    uint64_t foreign_generation; // stale Scheme wrappers are generation-checked
    // Binary tree structure
    Window *parent;
    Window *left;   // Left child for vertical split, top for horizontal
    Window *right;  // Right child for vertical split, bottom for horizontal

    SplitType split_type;
    Buffer *buffer;
    /* `foreign_generation' of those it showed before, the last one first */
    uint64_t history[WINDOW_HISTORY];
    uint64_t use_time; // Greater in the windows that were used later
    size_t point;

    float x, y;
    float scrollx, scrolly;
    double wheel_scroll_remainder;
    float width, height;
    float header_height; // Of the header line, which is above the window's top

    float split_ratio;
    float fixed_size; // What it gets of its parent whatever the ratio; 0: none
    bool is_selected;
    bool is_minibuffer;

    /* Cursor geometry used by update_window_scroll().  Typing normally moves
     * one character forward on the same line; retaining the last measured
     * metric lets that path update in O(1) instead of rescanning the line. */
    bool scroll_cursor_valid;
    size_t scroll_cursor_point;
    size_t scroll_cursor_line;
    float scroll_cursor_x;
    float scroll_cursor_max_x;
    float scroll_cursor_width;
    float scroll_cursor_height;
    float scroll_cursor_usable_width;
    float scroll_cursor_usable_height;
    float scroll_cursor_line_height;
    float scroll_cursor_top;
    void *scroll_cursor_font;
    bool scroll_cursor_truncate_lines;
    Buffer *scroll_cursor_buffer;
    uint64_t scroll_cursor_edit_serial;
    uint64_t scroll_cursor_layout_generation;

    /* Persistent prepared redisplay topology.  The plan contains no glyph or
     * GPU state; it is invalidated by semantic generations and survives idle
     * frames so draw_buffer() does not rediscover text-property face runs. */
    RenderPlan render_plan;
    Buffer *display_property_buffer;
    uint64_t display_property_generation;
    bool display_property_present;
};

typedef struct {
    uint64_t generation; // `foreign_generation' of the window
    SplitType split_type;
    float split_ratio, fixed_size;
    Buffer *buffer;
    size_t point;
    bool is_selected;
    float scrollx, scrolly;
    double wheel_scroll_remainder;
    int left_index;   // Index of left child in array  (-1 if leaf)
    int right_index;  // Index of right child in array (-1 if leaf)
} WindowSnapshot;

typedef struct {
    WindowSnapshot *windows; // Array of window snapshots
    int count;               // Number of windows
    int root_index;          // Index of root window
    float root_x, root_y;
    float  root_width, root_height;
} WindowConfiguration;


// TODO Minibuffer struct inside WindowManager
typedef struct {
    Window *root;
    Window *selected;
    Window *minibuffer_window;
    Window *previous_window;   // NOTE Only tracked for the modeline we might want to change name
    bool minibuffer_active;
    size_t minibuffer_message_start;
    float minibuffer_grown_height; // `grow-only' never shrinks below this
    int window_count;
    WindowConfiguration saved_config;
} WindowManager;

void wm_init(WindowManager *wm, Buffer *initial_buffer, Buffer *minibuffer,
             float x, float y, float width, float height, float line_height);
void wm_cleanup(WindowManager *wm);

/* Display BUFFER in WINDOW, where that buffer was last looked at. */
void window_show_buffer(Window *window, Buffer *buffer);
void split_window_below();
void split_window_right();

Window* split_root_window_below(int size);

/* A new window for BUFFER along a whole side of the frame, not selected. */
typedef enum { WINDOW_BELOW, WINDOW_ABOVE, WINDOW_LEFT, WINDOW_RIGHT } WindowSide;
Window *split_window(Window *window, WindowSide side, float size,
                     Buffer *buffer);
Window *split_frame(WindowSide side, Buffer *buffer);
/* Keep WINDOW, made by `split_frame', this large. */
void window_fix_lines(Window *window, int lines);
void window_fix_columns(Window *window, int columns);

void fit_window_to_buffer(Window *win);


/* WINDOW is the one that was used last. */
void window_note_used(Window *window);
Window* display_buffer(Buffer *buffer);

void delete_window();
/* Delete WINDOW, which is not the only one; the others keep their state. */
void remove_window(Window *window);
void delete_other_windows();
void other_window();
Window* next_window(Window *current);
Window* previous_window(Window *current);


// Window queries
bool is_leaf_window(Window *win);
bool is_minibuffer_window(Window *win);
int count_windows();
Window* get_selected_window();
Buffer* get_selected_buffer();
float calculate_minibuffer_height();
/* How many lines there is place for below the text of the minibuffer */
int minibuffer_rows_left(void);

// Layout and rendering
void wm_recalculate_layout();
void wm_draw(WindowManager *wm);

void balance_windows();
/* Make the selected window larger, or smaller for a negative number.  False if
 * it has no neighbour to take the room from. */
bool window_resize_lines(int lines);
bool window_resize_columns(int columns);
void window_layout_transpose(void);
void window_layout_flip(bool horizontal);

Window* window_create(Window *parent, Buffer *buffer);
void window_destroy(Window *win);

/* Upper bound on leaf windows in one frame; used to size stack arrays. */
#define MAX_LEAF_WINDOWS 256

/* Fills `leaves` with at most `max` leaf windows in left-to-right,
 * top-to-bottom order. Returns how many were written. */
int collect_leaf_windows(Window *win, Window **leaves, int max);

void debug_print_windows();

void wm_show_at_top(Window *win, size_t position);
void update_window_scroll(Window *win);
void wm_invalidate_scroll(void);
void update_windows_scroll();
void update_window_scroll_lerp(Window *win);

/* Called by the buffer/point mutation layer.  The helper only preserves the
 * cache when the new geometry is provably an adjacent non-newline position;
 * all other mutations conservatively invalidate it. */
void wm_note_point_change(Window *win, Buffer *buffer,
                          size_t old_point, size_t new_point);

void wm_reset_scroll_profile(void);
uint64_t wm_scroll_cache_fast_hits(void);
uint64_t wm_scroll_visibility_fast_hits(void);


// Window related editing functions

void recenter();
extern int recenter_positions;
void recenter_top_bottom();


void scroll_up_command();

void scroll_down_command();
void scroll_other_window();
void scroll_other_window_down();

void move_to_window_line();
extern int move_to_window_line_positions;
void move_to_window_line_top_bottom();


WindowConfiguration save_window_configuration();
void restore_window_configuration(WindowConfiguration *config);
void free_window_configuration(WindowConfiguration *config);
void recalculate_window_geometry(Window *win);

Window* window_at_pos(float x, float y);
size_t point_at_window_pos(Window *win, float click_x, float click_y);
void mouse_set_point(Window *window, int x, int y);

Window* get_buffer_window(Buffer *buffer);

/// Lisp

Lisp lisp_window_min_pixel_height(Lisp window_obj);
Lisp lisp_window_min_pixel_width(Lisp window_obj);

void init_wm_bindings(void);
