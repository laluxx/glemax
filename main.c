#include <libguile.h>
#include "context.h"
#include "font.h"
#include "input.h"
#include "obsidian.h"
#include "renderer.h"
#include "window.h"
#include <sys/select.h>
#include <unistd.h>
#include "buffer.h"
#include "faces.h"
#include "wm.h"
#include "lisp.h"
#include "edit.h"
#include "minibuf.h"
#include "frame.h"
#include "fringe.h"
#include "glemax.h"
#include "trace.h"
#include "util.h"

#define ROPE_IMPLEMENTATION
#include "rope.h"

// The frame whose OS window produced the current input event, if any.
static Frame *event_frame(void) {
    return frame_from_oswin(obs_current_event_window());
}

uint32_t sw = 500;
uint32_t sh = 500;


static bool is_vertical_motion(SCM proc) {
    return is_scm_proc(proc, "next-line") ||
        is_scm_proc(proc, "previous-line");
}

static bool is_argument_function(SCM proc) {
    return is_scm_proc(proc, "universal-argument") ||
        is_scm_proc(proc, "negative-argument") ||
        is_scm_proc(proc, "digit-argument");
}

static void before_keychord_hook(const char *notation, KeyChordBinding *binding) {
    clear_minibuffer_message();

    SCM this_command = binding->action.scheme_proc;
    scm_c_define("this-command", this_command);

    SCM this_command_event;
    if (notation && strlen(notation) == 1) this_command_event = scm_from_char(notation[0]);
    else this_command_event = scm_from_locale_string(notation);
    scm_c_define("this-command-event", this_command_event);

    // Store notation for self-insert-command to use
    if (is_scm_proc(binding->action.scheme_proc, "self-insert-command")) {
        last_notation = notation;
    }

    if (scm_get_bool("make-pointer-invisible-on-keychords", true) &&
        scm_get_bool("pointer-visible", true)) {
        hideCursor();
        scm_c_define("pointer-visible", SCM_BOOL_F);
    }
}

static void after_keychord_hook(const char *notation, KeyChordBinding *binding) {
    reset_cursor_blink(current_buffer);
    update_windows_scroll();
    int arg = get_prefix_arg();

    /* update_region_highlight(current_buffer); */ // HERE

    if (!is_scm_proc(binding->action.scheme_proc, "recenter-top-bottom") &&
        !is_scm_proc(binding->action.scheme_proc, "move-to-window-line-top-bottom"))
        recenter_positions = 0;

    // Handle digit argument
    if (is_scm_proc(binding->action.scheme_proc, "digit-argument")) {
        argument_manually_set = true;
        bool was_negative = false;

        // Remember current sign
        was_negative = (arg < 0);

        // If the last command was negative_argument and arg is still -1 or 1,
        // reset to 0 but preserve the sign (we're starting fresh)
        if (is_scm_proc(last_command, "negative-argument") && (arg == -1 || arg == 1)) {
            arg = 0;
            set_prefix_arg(arg);
        }

        // If the last command wasn't a digit or negative argument, reset completely
        else if (!is_scm_proc(last_command, "digit-argument") &&
                 !is_scm_proc(last_command, "negative-argument")) {
            arg = 0;
            set_prefix_arg(arg);
            was_negative = false;
        }


        if (was_negative) arg = -arg;  // Make it positive temporarily
        set_prefix_arg(arg);

        // Extract the digit from notation (e.g., "C-5" -> 5)
        const char *p = notation;
        while (*p) {
            if (*p >= '0' && *p <= '9') {
                int digit = *p - '0';

                // Check if multiplying by 10 would overflow
                if (arg <= INT_MAX / 10) {
                    int new_arg = arg * 10;
                    // Check if adding the digit would overflow
                    if (new_arg <= INT_MAX - digit) {
                        arg = new_arg + digit;
                        set_prefix_arg(arg);
                    }
                    // else: silently ignore the digit (overflow would occur)
                }
                // else: silently ignore the digit (overflow would occur)
                break;
            }
            p++;
        }

        // Restore the sign
        if (was_negative) arg = -arg;
        set_prefix_arg(arg);

        // Display the current arg value
        char msg[32];
        snprintf(msg, sizeof(msg), "C-u %d", arg);
        message(msg);

        set_raw_prefix_arg(false);
    } else if (!is_argument_function(binding->action.scheme_proc)) {
        arg = 1;
        set_prefix_arg(arg);
        argument_manually_set = false;
        set_raw_prefix_arg(false);
    }

    if (!is_vertical_motion(binding->action.scheme_proc)) {
        update_goal_column();
        scm_setq_impl(scm_from_utf8_symbol("line-move-visual-goal-x"), SCM_BOOL_F);
    }


    last_command_was_kill = is_kill_command(binding->action.scheme_proc);
    last_command = binding->action.scheme_proc;
    scm_c_define("last-command", last_command);

    SCM last_command_event;
    if (notation && strlen(notation) == 1) last_command_event = scm_from_char(notation[0]);
    else last_command_event = scm_from_locale_string(notation);
    scm_c_define("last-command-event", last_command_event);

    last_command_was_undo =  is_scm_proc(binding->action.scheme_proc, "undo")
                          || is_scm_proc(binding->action.scheme_proc, "undo-redo")
                          || is_scm_proc(binding->action.scheme_proc, "undo-only");

    // Run post-command-hook
    run_scheme_hook("post-command-hook");
}


static GLFWcursor* arrow_cursor = NULL;
static GLFWcursor* hresize_cursor = NULL;
static GLFWcursor* vresize_cursor = NULL;
static GLFWcursor* current_cursor = NULL;

static void init_cursors() {
    arrow_cursor = createStandardCursor(ARROW_CURSOR);
    hresize_cursor = createStandardCursor(HRESIZE_CURSOR);
    vresize_cursor = createStandardCursor(VRESIZE_CURSOR);
    current_cursor = arrow_cursor;  // Set initial cursor
}

// Returns true if the position is on a window divider
static bool is_on_divider(float x, float y, Window *win, Window **out_parent) {
    if (!win || is_leaf_window(win)) return false;

    if (win->split_type == SPLIT_VERTICAL) {
        float divider_x = win->x + win->width * win->split_ratio;
        float divider_width = 1.0f;  // TODO Once window dividers width is customizable
                                     // change this to use the customized one

        // Check if mouse is within divider bounds
        if (x >= divider_x - divider_width / 2 &&
            x <= divider_x + divider_width / 2 &&
            y >= win->y &&
            y <= win->y + win->height) {
            if (out_parent) *out_parent = win;
            return true;
        }
    }

    // Recursively check children
    if (is_on_divider(x, y, win->left, out_parent)) return true;
    if (is_on_divider(x, y, win->right, out_parent)) return true;

    return false;
}

static bool is_on_draggable_modeline(float x, float y, Window *win, Window **out_parent) {
    if (!win) return false;

    // If it's a leaf window with a modeline
    if (is_leaf_window(win) && !win->is_minibuffer) {
        Font *font = get_face_font(get_face(FACE_DEFAULT));
        float line_height = font->ascent + font->descent;
        float modeline_y = win->y;

        // Check if mouse is on this window's modeline
        if (x >= win->x && x <= win->x + win->width &&
            y >= modeline_y && y <= modeline_y + line_height) {

            // Now check if this window has a horizontal split parent with this window on top
            // We need to traverse up to find the parent
            // For now, we'll check in the parent finding logic
            if (out_parent) {
                *out_parent = win;
            }
            return true;
        }
    }

    // Recursively check children
    bool found = false;
    if (win->left) {
        found = is_on_draggable_modeline(x, y, win->left, out_parent);
        if (found) return true;
    }
    if (win->right) {
        found = is_on_draggable_modeline(x, y, win->right, out_parent);
        if (found) return true;
    }

    return false;
}

// Check if 'target' is a descendant of 'node' (or is the node itself)
static bool is_descendant_of(Window *node, Window *target) {
    if (!node) return false;
    if (node == target) return true;

    if (is_leaf_window(node)) return false;

    return is_descendant_of(node->left, target) || is_descendant_of(node->right, target);
}

// Find the horizontal split parent where this window is in the top child subtree
static Window* find_horizontal_split_parent(Window *root, Window *target) {
    if (!root || is_leaf_window(root)) return NULL;

    // Search children first so nested C-x 2 layouts select the nearest
    // horizontal ancestor. Checking root first would make a modeline in the
    // top pane of an inner split resize the outer split below it.
    Window *result = find_horizontal_split_parent(root->left, target);
    if (result) return result;
    result = find_horizontal_split_parent(root->right, target);
    if (result) return result;

    // This is the nearest matching parent only after no deeper split owns the
    // target. The modeline is draggable only for a top/left child.
    if (root->split_type == SPLIT_HORIZONTAL && is_descendant_of(root->left, target)) {
        return root;
    }
    return NULL;
}


// Store absolute positions of all dividers when drag starts
typedef struct {
    Window *window;
    float absolute_position;  // Absolute X or Y position
} DividerPosition;

static DividerPosition saved_dividers[64];
static int saved_divider_count = 0;

static bool is_dragging_divider = false;
static bool is_dragging_modeline = false;
static Window *dragging_divider_parent = NULL;
static Window *dragging_modeline_window = NULL;
static Window *dragging_modeline_parent = NULL;

static float drag_start_x = 0;
static float drag_start_y = 0;
static float drag_start_ratio = 0;


static void save_divider_positions(Window *win, bool vertical, Window *exclude) {
    if (!win || is_leaf_window(win)) return;

    // Only save dividers of the same orientation (vertical or horizontal)
    if ((vertical && win->split_type == SPLIT_VERTICAL) ||
        (!vertical && win->split_type == SPLIT_HORIZONTAL)) {

        // Don't save the divider we're dragging
        if (win != exclude) {
            if (saved_divider_count < 64) {
                saved_dividers[saved_divider_count].window = win;
                if (vertical) {
                    saved_dividers[saved_divider_count].absolute_position =
                        win->x + win->width * win->split_ratio;
                } else {
                    saved_dividers[saved_divider_count].absolute_position =
                        win->y + win->height * win->split_ratio;
                }
                saved_divider_count++;
            }
        }
    }

    save_divider_positions(win->left, vertical, exclude);
    save_divider_positions(win->right, vertical, exclude);
}

// Check if a window's children would all meet minimum size requirements with given ratio
static bool check_min_sizes_recursive(Window *win, bool is_vertical) {
    if (!win || is_leaf_window(win)) return true;

    // Get minimum sizes from Scheme functions
    float min_width_pixels = scm_to_double(scm_window_min_pixel_width(SCM_UNDEFINED));
    float min_height_pixels = scm_to_double(scm_window_min_pixel_height(SCM_UNDEFINED));

    // Check this window's split
    if ((is_vertical && win->split_type == SPLIT_VERTICAL) ||
        (!is_vertical && win->split_type == SPLIT_HORIZONTAL)) {

        float size = is_vertical ? win->width : win->height;
        float min_size = is_vertical ? min_width_pixels : min_height_pixels;
        float left_size = size * win->split_ratio;
        float right_size = size * (1.0f - win->split_ratio);

        // If either child is too small, fail
        if (left_size < min_size || right_size < min_size) {
            return false;
        }
    }

    // Recursively check children
    if (!check_min_sizes_recursive(win->left, is_vertical)) return false;
    if (!check_min_sizes_recursive(win->right, is_vertical)) return false;

    return true;
}

// Restore divider positions, but allow them to move if constrained
// Returns true if all dividers were successfully restored without violating min size
static bool restore_divider_positions() {
    // Get minimum sizes from Scheme functions
    float min_width_pixels = scm_to_double(scm_window_min_pixel_width(SCM_UNDEFINED));
    float min_height_pixels = scm_to_double(scm_window_min_pixel_height(SCM_UNDEFINED));

    for (int i = 0; i < saved_divider_count; i++) {
        Window *win = saved_dividers[i].window;
        float target_abs_pos = saved_dividers[i].absolute_position;

        if (win->split_type == SPLIT_VERTICAL) {
            float new_ratio = (target_abs_pos - win->x) / win->width;
            float min_ratio = min_width_pixels / win->width;
            float max_ratio = 1.0f - min_ratio;

            // If we need to clamp, it means this divider is being pushed
            // Update its saved position so it doesn't snap back
            if (new_ratio < min_ratio) {
                new_ratio = min_ratio;
                saved_dividers[i].absolute_position = win->x + win->width * new_ratio;
            } else if (new_ratio > max_ratio) {
                new_ratio = max_ratio;
                saved_dividers[i].absolute_position = win->x + win->width * new_ratio;
            }

            win->split_ratio = new_ratio;
        } else if (win->split_type == SPLIT_HORIZONTAL) {
            float new_ratio = (target_abs_pos - win->y) / win->height;
            float min_ratio = min_height_pixels / win->height;
            float max_ratio = 1.0f - min_ratio;

            // If we need to clamp, it means this divider is being pushed
            // Update its saved position so it doesn't snap back
            if (new_ratio < min_ratio) {
                new_ratio = min_ratio;
                saved_dividers[i].absolute_position = win->y + win->height * new_ratio;
            } else if (new_ratio > max_ratio) {
                new_ratio = max_ratio;
                saved_dividers[i].absolute_position = win->y + win->height * new_ratio;
            }

            win->split_ratio = new_ratio;
        }
    }

    return true;
}

static void mouse_button_callback(int button, int action, int mods) {
    (void)mods;
    if (button == MOUSE_BUTTON_LEFT) {
        GLFWwindow *ew = obs_window_glfw(obs_current_event_window());
        Frame *ef = event_frame();
        if (!ef) return;
        if (ef != selected_frame) select_frame(ef);   // click-to-select frames

        double xpos, ypos;
        getCursorPos(ew, &xpos, &ypos);

        float x = (float)xpos;
        float y = (float)ef->height - (float)ypos;

        if (action == PRESS) {
            // Check if clicking on a vertical divider first (higher priority)
            Window *divider_parent = NULL;
            if (is_on_divider(x, y, selected_frame->wm.root, &divider_parent)) {
                // Start dragging the divider
                is_dragging_divider = true;
                dragging_divider_parent = divider_parent;
                drag_start_x = x;
                drag_start_y = y;
                drag_start_ratio = divider_parent->split_ratio;

                // Save all other divider positions
                saved_divider_count = 0;
                bool is_vertical = (divider_parent->split_type == SPLIT_VERTICAL);
                save_divider_positions(selected_frame->wm.root, is_vertical, divider_parent);

                return;
            }

            // Check if clicking on a draggable modeline - set up drag but don't switch window yet
            Window *modeline_window = NULL;
            if (is_on_draggable_modeline(x, y, selected_frame->wm.root, &modeline_window)) {
                // Find the horizontal split parent
                Window *h_parent = find_horizontal_split_parent(selected_frame->wm.root, modeline_window);
                if (h_parent) {
                    // Start dragging the modeline
                    is_dragging_modeline = true;
                    dragging_modeline_window = modeline_window;
                    dragging_modeline_parent = h_parent;
                    drag_start_x = x;
                    drag_start_y = y;
                    drag_start_ratio = h_parent->split_ratio;

                    // Save all other horizontal divider positions
                    saved_divider_count = 0;
                    save_divider_positions(selected_frame->wm.root, false, h_parent); // false = horizontal

                    // Return here - we'll handle window selection on RELEASE
                    return;
                }
            }

            // Get font for line height calculation
            Font *font = get_face_font(get_face(FACE_DEFAULT));
            float line_height = font->ascent + font->descent;

            // Check if we clicked on minibuffer (bottom line of frame)
            if (!selected_frame->wm.minibuffer_active && y < line_height) {
                call_scheme_procedure("view-echo-area-messages");
                return;
            }

            // Find window at this position
            Window *clicked_window = window_at_pos(x, y);

            if (clicked_window) {
                // Check if click is on the modeline (non-draggable)
                float modeline_y = clicked_window->y;
                float modeline_height = line_height;

                bool clicked_on_modeline = !clicked_window->is_minibuffer &&
                                           y >= modeline_y &&
                                           y < modeline_y + modeline_height;

                // Handle non-draggable modeline click - just switch window, don't move cursor
                if (clicked_on_modeline) {
                    // Save point in current window if switching
                    if (clicked_window != selected_frame->wm.selected) {
                        selected_frame->wm.selected->point = current_buffer->pt;

                        // Deselect old window
                        selected_frame->wm.selected->is_selected = false;

                        // Select new window
                        clicked_window->is_selected = true;
                        selected_frame->wm.selected = clicked_window;

                        // Update global buffer pointer and restore point
                        current_buffer = clicked_window->buffer;
                        current_buffer->pt = clicked_window->point;
                    }
                    return;
                }

                // Save point in current window if switching
                if (clicked_window != selected_frame->wm.selected) {
                    selected_frame->wm.selected->point = current_buffer->pt;

                    // Deselect old window
                    selected_frame->wm.selected->is_selected = false;

                    // Select new window
                    clicked_window->is_selected = true;
                    selected_frame->wm.selected = clicked_window;

                    // Update global buffer pointer and restore point
                    current_buffer = clicked_window->buffer;
                    current_buffer->pt = clicked_window->point;
                }

                // Normal click - set point to clicked position within the window
                mouse_set_point(clicked_window, x, y);
                /* update_region_highlight(clicked_window->buffer); */ // HERE
            }
        } else if (action == RELEASE) {
            // Handle window selection on release for draggable modelines
            if (is_dragging_modeline && dragging_modeline_window) {
                // Check if we actually dragged (mouse moved significantly)
                float drag_threshold = 2.0f; // pixels (exactly like Emacs)
                float dx = x - drag_start_x;
                float dy = y - drag_start_y;
                float distance = sqrtf(dx * dx + dy * dy);

                // Only select window if we didn't actually drag
                if (distance < drag_threshold) {
                    // Find window at release position
                    Window *released_window = window_at_pos(x, y);

                    // If we released on the same window we started on, select it
                    if (released_window == dragging_modeline_window) {
                        if (released_window != selected_frame->wm.selected) {
                            selected_frame->wm.selected->point = current_buffer->pt;

                            // Deselect old window
                            selected_frame->wm.selected->is_selected = false;

                            // Select new window
                            released_window->is_selected = true;
                            selected_frame->wm.selected = released_window;

                            // Update global buffer pointer and restore point
                            current_buffer = released_window->buffer;
                            current_buffer->pt = released_window->point;
                        }
                    }
                }
            }

            // Stop dragging
            if (is_dragging_divider) {
                is_dragging_divider = false;
                dragging_divider_parent = NULL;
                saved_divider_count = 0;
            }
            if (is_dragging_modeline) {
                is_dragging_modeline = false;
                dragging_modeline_window = NULL;
                dragging_modeline_parent = NULL;
                saved_divider_count = 0;
            }
        }
    }
    reset_cursor_blink(current_buffer);
}

static void scroll_callback(double xoffset, double yoffset) {
    (void)xoffset;
    // Get mouse position
    Frame *ef = event_frame();
    if (!ef) return;
    if (ef != selected_frame) select_frame(ef);

    double xpos, ypos;
    getCursorPos(obs_window_glfw(obs_current_event_window()), &xpos, &ypos);

    // Convert to screen coordinates
    float x = (float)xpos;
    float y = (float)ef->height - (float)ypos;

    // Find window at this position
    Window *scroll_window = window_at_pos(x, y);

    if (!scroll_window) return;

    // Save current selection state
    Window *original_selected = selected_frame->wm.selected;
    Buffer *original_buffer = current_buffer;
    size_t original_point = current_buffer->pt;

    // Temporarily switch to the window under the mouse
    selected_frame->wm.selected = scroll_window;
    current_buffer = scroll_window->buffer;
    current_buffer->pt = scroll_window->point;

    // Set up prefix argument for scroll amount (2 lines)
    bool saved_manually_set = argument_manually_set;
    int saved_arg = get_prefix_arg();

    argument_manually_set = true;
    set_prefix_arg(2);

    // Scroll based on direction
    if (yoffset > 0) {
        // Scroll down (content moves down, window view moves up)
        scroll_down_command();
    } else if (yoffset < 0) {
        // Scroll up (content moves up, window view moves down)
        scroll_up_command();
    }

    // Restore prefix argument state
    argument_manually_set = saved_manually_set;
    set_prefix_arg(saved_arg);

    // Restore original selection if it was different
    if (scroll_window != original_selected) {
        // Save the scrolled window's point
        scroll_window->point = current_buffer->pt;

        // Restore original selection
        selected_frame->wm.selected = original_selected;
        current_buffer = original_buffer;
        current_buffer->pt = original_point;
    }

    reset_cursor_blink(current_buffer);
}

double lastX = WIDTH / 2.0f, lastY = HEIGHT / 2.0f;

// Helper function to snap to character width boundaries
static float snap_delta_to_char_width(float delta, float char_width, bool moving_positive) {
    if (char_width <= 0 || delta == 0) {
        return delta;
    }

    // Get the absolute delta and sign
    float abs_delta = fabsf(delta);

    // Snap the absolute delta
    float snapped_abs_delta;
    if (abs_delta < char_width) {
        // If delta is less than one char width, snap to either 0 or 1 char width
        // depending on if we've moved more than halfway
        snapped_abs_delta = (abs_delta >= char_width * 0.5f) ? char_width : 0.0f;
    } else {
        // Snap to nearest char width boundary in the direction of movement
        if (moving_positive) {
            snapped_abs_delta = ceilf(abs_delta / char_width) * char_width;
        } else {
            snapped_abs_delta = floorf(abs_delta / char_width) * char_width;
        }
    }

    // Restore the sign
    return (delta >= 0) ? snapped_abs_delta : -snapped_abs_delta;
}


// TODO Fix windows pushing eachoter after reaching
// min-width or min-height, it doesn't work really nice rn
// TODO Fix cursor hiding after we move at least once
// on a window divider thus changing the cursor
static void cursor_pos_callback(double xpos, double ypos) {
    double xoffset = xpos - lastX;
    double yoffset = lastY - ypos;
    (void)xoffset;
    (void)yoffset;

    // Only show if pointer is currently hidden
    if (!scm_get_bool("pointer-visible", true)) {
        showCursor();
        scm_c_define("pointer-visible", SCM_BOOL_T);
    }

    Frame *ef = event_frame();
    if (!ef) return;
    float x = (float)xpos;
    float y = (float)ef->height - (float)ypos;

    // Handle divider dragging
    if (is_dragging_divider && dragging_divider_parent) {
        bool is_vertical = (dragging_divider_parent->split_type == SPLIT_VERTICAL);
        bool pixelwise = scm_get_bool("window-resize-pixelwise", false);

        if (is_vertical) {
            // Vertical split - handle horizontal dragging
            float delta_x = x - drag_start_x;

            // Apply character-wise snapping to the delta, not the position
            if (!pixelwise) {
                float char_width = frame_char_width(selected_frame);
                bool moving_right = delta_x > 0;
                delta_x = snap_delta_to_char_width(delta_x, char_width, moving_right);
            }

            float new_position = drag_start_ratio * dragging_divider_parent->width + delta_x;
            float new_ratio = new_position / dragging_divider_parent->width;

            // Get minimum width in pixels
            float min_width = scm_to_double(scm_window_min_pixel_width(SCM_UNDEFINED));
            float min_ratio = min_width / dragging_divider_parent->width;
            float max_ratio = 1.0f - min_ratio;
            new_ratio = fmaxf(min_ratio, fminf(max_ratio, new_ratio));

            // Save old ratio for potential revert
            float old_ratio = dragging_divider_parent->split_ratio;

            // Apply new ratio
            dragging_divider_parent->split_ratio = new_ratio;
            wm_recalculate_layout();
            restore_divider_positions();
            wm_recalculate_layout();

            // Check if all windows still meet minimum size requirements
            if (!check_min_sizes_recursive(selected_frame->wm.root, is_vertical)) {
                // Revert - minimum size violated
                dragging_divider_parent->split_ratio = old_ratio;
                wm_recalculate_layout();
                restore_divider_positions();
                wm_recalculate_layout();
            }

        } else {
            // Horizontal split - handle vertical dragging
            float delta_y = y - drag_start_y;

            // Apply line-wise snapping to the delta
            if (!pixelwise) {
                float line_height = selected_frame->line_height;
                bool moving_down = delta_y > 0;
                delta_y = snap_delta_to_char_width(delta_y, line_height, moving_down);
            }

            float new_position = drag_start_ratio * dragging_divider_parent->height + delta_y;
            float new_ratio = new_position / dragging_divider_parent->height;

            // Get minimum height in pixels
            float min_height = scm_to_double(scm_window_min_pixel_height(SCM_UNDEFINED));
            float min_ratio = min_height / dragging_divider_parent->height;
            float max_ratio = 1.0f - min_ratio;
            new_ratio = fmaxf(min_ratio, fminf(max_ratio, new_ratio));

            // Save old ratio for potential revert
            float old_ratio = dragging_divider_parent->split_ratio;

            // Apply new ratio
            dragging_divider_parent->split_ratio = new_ratio;
            wm_recalculate_layout();
            restore_divider_positions();
            wm_recalculate_layout();

            // Check if all windows still meet minimum size requirements
            if (!check_min_sizes_recursive(selected_frame->wm.root, is_vertical)) {
                // Revert - minimum size violated
                dragging_divider_parent->split_ratio = old_ratio;
                wm_recalculate_layout();
                restore_divider_positions();
                wm_recalculate_layout();
            }
        }
        update_windows_scroll();
    }
    // Handle modeline dragging (vertical resize)
    else if (is_dragging_modeline && dragging_modeline_parent) {
        bool pixelwise = scm_get_bool("window-resize-pixelwise", false);

        // Horizontal split - handle vertical dragging
        float delta_y = y - drag_start_y;

        // Apply line-wise snapping to the delta
        if (!pixelwise) {
            float line_height = selected_frame->line_height;
            bool moving_down = delta_y > 0;
            delta_y = snap_delta_to_char_width(delta_y, line_height, moving_down);
        }

        float new_position = drag_start_ratio * dragging_modeline_parent->height + delta_y;
        float new_ratio = new_position / dragging_modeline_parent->height;

        // Get minimum height in pixels
        float min_height = scm_to_double(scm_window_min_pixel_height(SCM_UNDEFINED));
        float min_ratio = min_height / dragging_modeline_parent->height;
        float max_ratio = 1.0f - min_ratio;
        new_ratio = fmaxf(min_ratio, fminf(max_ratio, new_ratio));

        // Save old ratio for potential revert
        float old_ratio = dragging_modeline_parent->split_ratio;

        // Apply new ratio
        dragging_modeline_parent->split_ratio = new_ratio;
        wm_recalculate_layout();
        restore_divider_positions();
        wm_recalculate_layout();

        // Check if all windows still meet minimum size requirements
        if (!check_min_sizes_recursive(selected_frame->wm.root, false)) {  // false = horizontal
            // Revert - minimum size violated
            dragging_modeline_parent->split_ratio = old_ratio;
            wm_recalculate_layout();
            restore_divider_positions();
            wm_recalculate_layout();
        }
        update_windows_scroll();
    }
    else {
        // Not dragging - update cursor based on hover position
        Window *divider_parent = NULL;
        Window *modeline_window = NULL;
        GLFWcursor* desired_cursor = arrow_cursor;

        // Check vertical dividers first (higher priority)
        if (is_on_divider(x, y, selected_frame->wm.root, &divider_parent)) {
            desired_cursor = hresize_cursor;
        }
        // Then check draggable modelines
        else if (is_on_draggable_modeline(x, y, selected_frame->wm.root, &modeline_window)) {
            Window *h_parent = find_horizontal_split_parent(selected_frame->wm.root, modeline_window);
            if (h_parent) {
                desired_cursor = vresize_cursor;
            }
        }

        // ONLY change cursor if it's different from current
        if (desired_cursor != current_cursor) {
            setCursor(desired_cursor);
            current_cursor = desired_cursor;
        }
    }

    lastX = xpos;
    lastY = ypos;
}


static void window_resize_callback(int width, int height) {
    // Route to the frame whose OS window was resized (this may not be the
    // selected frame).
    Frame *f = event_frame();
    if (!f) f = selected_frame;

    f->height = height;
    f->width = width;

    // This callback belongs to one native window.  Its layout must not read
    // selected_frame, which may be a different frame while events are
    // drained.
    float minibuffer_height = f->line_height;

    f->wm.root->x = 0;
    f->wm.root->y = minibuffer_height;
    f->wm.root->width = width;
    f->wm.root->height = height - minibuffer_height;

    f->wm.minibuffer_window->width = width;
    f->wm.minibuffer_window->height = minibuffer_height;

    // Only recalculate if there are splits
    if (!is_leaf_window(f->wm.root)) {
        recalculate_window_geometry(f->wm.root);
    }

    // We might make the modeline bump
    // into the cursor while resizing
    if (f == selected_frame)
        update_windows_scroll();
    bool inhibit_cursor_blink_on_frame_resize = scm_get_bool("inhibit-cursor-blink-on-frame-resize", true);
    if (inhibit_cursor_blink_on_frame_resize) reset_cursor_blink(current_buffer);

    frame_resized_since_last_complete = true;

    /* printf("Width: %i, Height: %i\n", width, height); */
}

static void window_focus_callback(int focused) {
    Frame *ef = event_frame();
    if (!ef) ef = selected_frame;

    if (focused) {
        ef->focused = true;
        // Keyboard input follows OS focus: make the focused frame the
        // selected one, like Emacs does.
        if (ef != selected_frame) select_frame(ef);
    } else {
        ef->focused = false;
    }
}

// NOTE This won’t work on Wayland (Future of Desktop btw)
static void window_pos_callback(int xpos, int ypos) {
    Frame *f = event_frame();
    if (!f) f = selected_frame;
    f->x = xpos;
    f->y = ypos;
    printf("Frame position: %i %i\n", xpos, ypos);
}

// ── Command line ─────────────────────────────────────────────────────────────
// Two personalities:
//
//   * GUI (default): -e/--eval expressions are collected and run right after
//     startup, as always.  Other options keep their historical behavior of
//     being handed to Guile.
//
//   * --batch / --script: a full Emacs-style batch pipeline.  No window, no
//     Vulkan, no X11, no init file (batch implies -q, like Emacs).  Stdout
//     belongs to the script; `message` goes to stderr.  Options are processed
//     left to right, so -L affects later -l, and any error exits 255.

typedef enum {
    OP_EVAL,      // --eval EXPR / -e EXPR / --eval=EXPR
    OP_LOAD,      // -l FILE / --load FILE / --script FILE
    OP_FUNCALL,   // -f FUNC / --funcall FUNC
    OP_INSERT,    // --insert FILE
    OP_VISIT,     // positional FILE / --visit / --file / --find-file
    OP_DIRECTORY, // -L DIR / --directory DIR
    OP_KILL,      // --kill
    OP_ARGV,      // argument following --script FILE; part of (argv), not executed
    OP_UNKNOWN,   // unknown option; signalled in the pipeline, Emacs-style
} OpKind;

typedef struct {
    OpKind      kind;
    const char *arg;
} BatchOp;

#define MAX_BATCH_OPS 1024
static BatchOp batch_ops[MAX_BATCH_OPS];
static int     batch_op_count = 0;

static void add_op(OpKind kind, const char *arg) {
    if (batch_op_count < MAX_BATCH_OPS)
        batch_ops[batch_op_count++] = (BatchOp){kind, arg};
}

static bool opt_batch = false;
static int  g_argc;
static char **g_argv;

typedef struct {
    bool print_evals;   // GUI startup evals print their value (historical);
                        // batch evals are silent, like Emacs --eval.
    bool stop;          // set by --kill / (kill-emacs)
} OpContext;

static void print_usage(const char *prog) {
    printf("Usage: %s [options] [file...]\n", prog);
    printf("\n");
    printf("Batch mode (--batch or --script): no display, no GPU, stdout belongs\n");
    printf("to the script.  Options are processed left to right.\n");
    printf("\n");
    printf("  -e, --eval EXPR        evaluate EXPR after startup; repeatable\n");
    printf("      --eval=EXPR        same as --eval EXPR\n");
    printf("  -l, --load FILE        load FILE; relative names search the -L path\n");
    printf("  -f, --funcall FUNC     call FUNC as a command\n");
    printf("      --insert FILE      insert FILE contents at point\n");
    printf("      --visit FILE       visit FILE (same as a positional file)\n");
    printf("  -L, --directory DIR    prepend DIR to the load path\n");
    printf("      --kill             stop processing options and exit\n");
    printf("      --batch            run the batch pipeline and exit\n");
    printf("      --script FILE      like --batch; run FILE and pass the remaining\n");
    printf("                         arguments to the script as `argv'\n");
    printf("  -h, --help             show this help and exit\n");
    printf("      --version          print the version and exit\n");
    printf("\n");
    printf("GUI mode: -e/--eval expressions run at startup; other options are\n");
    printf("passed through to the Scheme runtime as before.\n");
}

static const char *need_arg(int argc, char **argv, int *i) {
    if (*i + 1 >= argc) {
        fprintf(stderr, "%s: option %s requires an argument\n", argv[0], argv[*i]);
        exit(2);
    }
    return argv[++*i];
}

// Consume our options, writing the argv that Guile should see to `out` (which
// must have room for argc + 1 entries) and returning its new length.  In batch
// mode Guile gets only argv[0]; every remaining argument becomes an op.
static int parse_command_line(int argc, char **argv, char **out) {
    int n = 0;
    out[n++] = argv[0];
    bool script_args = false;  // after --script FILE everything is script argv

    for (int i = 1; i < argc; i++) {
        const char *arg = argv[i];

        if (script_args) {
            add_op(OP_ARGV, arg);
        } else if (!strcmp(arg, "-e") || !strcmp(arg, "--eval")) {
            add_op(OP_EVAL, need_arg(argc, argv, &i));
        } else if (!strncmp(arg, "--eval=", 7)) {
            add_op(OP_EVAL, arg + 7);
        } else if (!strcmp(arg, "--batch")) {
            opt_batch = true;
        } else if (!strcmp(arg, "--script")) {
            opt_batch = true;
            script_args = true;
            add_op(OP_LOAD, need_arg(argc, argv, &i));
        } else if (!strncmp(arg, "--script=", 9)) {
            opt_batch = true;
            script_args = true;
            add_op(OP_LOAD, arg + 9);
        } else if (!strcmp(arg, "-l") || !strcmp(arg, "--load")) {
            add_op(OP_LOAD, need_arg(argc, argv, &i));
        } else if (!strncmp(arg, "--load=", 7)) {
            add_op(OP_LOAD, arg + 7);
        } else if (!strcmp(arg, "-f") || !strcmp(arg, "--funcall")) {
            add_op(OP_FUNCALL, need_arg(argc, argv, &i));
        } else if (!strcmp(arg, "--insert")) {
            add_op(OP_INSERT, need_arg(argc, argv, &i));
        } else if (!strcmp(arg, "--visit") || !strcmp(arg, "--file") ||
                   !strcmp(arg, "--find-file")) {
            add_op(OP_VISIT, need_arg(argc, argv, &i));
        } else if (!strcmp(arg, "-L") || !strcmp(arg, "--directory")) {
            add_op(OP_DIRECTORY, need_arg(argc, argv, &i));
        } else if (!strncmp(arg, "--directory=", 12)) {
            add_op(OP_DIRECTORY, arg + 12);
        } else if (!strcmp(arg, "--kill")) {
            add_op(OP_KILL, NULL);
        } else if (!strcmp(arg, "-q") || !strcmp(arg, "--no-init-file") ||
                   !strcmp(arg, "--no-site-file") || !strcmp(arg, "-Q") ||
                   !strcmp(arg, "--quick") || !strcmp(arg, "--no-splash") ||
                   !strcmp(arg, "--no-x-resources") || !strcmp(arg, "-nw") ||
                   !strcmp(arg, "--no-window-system") || !strcmp(arg, "--terminal")) {
            // Accepted and implied: batch never loads an init file and never
            // opens a display, and the GUI has no splash or site init either.
        } else if (!strcmp(arg, "-h") || !strcmp(arg, "--help")) {
            print_usage(argv[0]);
            exit(0);
        } else if (!strcmp(arg, "--version")) {
            printf("glemax 0.1\n");
            exit(0);
        } else if (opt_batch) {
            if (arg[0] == '-') add_op(OP_UNKNOWN, arg);
            else add_op(OP_VISIT, arg);
        } else {
            out[n++] = argv[i];  // GUI: Guile keeps its historical behavior
        }
    }

    out[n] = NULL;
    return n;
}

// ── Batch pipeline ───────────────────────────────────────────────────────────

// Report an uncaught Scheme error the way Emacs batch does: "Error: <key>
// (<args>)" on stderr, exit status 255.  scm_error (C subrs) throws
// (subr message fmt-args data); plain `error' throws (message . rest).  Reduce
// both to the message Emacs would show, wrapped as a one-element list.
static SCM batch_error_handler(void *data, SCM key, SCM args) {
    (void)data;
    SCM printable = args;

    // Emacs prints the formatted message wrapped in a one-element list:
    // Error: error ("boom").  Unrecognized throw shapes print the raw args.
    char *msg = scm_error_message(args);
    if (msg) {
        printable = scm_list_1(scm_from_locale_string(msg));
        free(msg);
    }

    SCM port = scm_open_output_string();
    scm_display(scm_from_locale_string("Error: "), port);
    scm_display(key, port);
    scm_display(scm_from_locale_string(" "), port);
    scm_write(printable, port);
    SCM str = scm_get_output_string(port);
    scm_close_port(port);

    char *line = scm_to_utf8_string(str);
    fprintf(stderr, "\n%s\n", line);
    free(line);
    fflush(stderr);
    exit(255);
    return SCM_UNSPECIFIED;  // unreachable
}

static SCM batch_ops_body(void *data) {
    OpContext *ctx = data;

    for (int i = 0; i < batch_op_count && !ctx->stop; i++) {
        BatchOp *op = &batch_ops[i];
        switch (op->kind) {
        case OP_EVAL:
            if (ctx->print_evals) scm_eval_and_print(op->arg);
            else scm_c_eval_string(op->arg);
            break;
        case OP_LOAD: {
            // Emacs -l tries the literal name first, then load-path.  Guile's
            // `load' only resolves relative to the cwd, so do the fallback
            // here against %load-path (which -L prepends to).
            SCM path = SCM_BOOL_F;
            if (op->arg[0] == '/' || access(op->arg, R_OK) == 0) {
                path = scm_from_locale_string(op->arg);
            } else {
                SCM lp = scm_variable_ref(scm_c_lookup("%load-path"));
                for (SCM rest = lp; scm_is_pair(rest) && scm_is_false(path);
                     rest = scm_cdr(rest)) {
                    char *dir = scm_to_utf8_string(scm_car(rest));
                    size_t len = strlen(dir) + strlen(op->arg) + 2;
                    char *full = malloc(len);
                    if (full) {
                        snprintf(full, len, "%s/%s", dir, op->arg);
                        if (access(full, R_OK) == 0)
                            path = scm_from_utf8_string(full);
                        free(full);
                    }
                    free(dir);
                }
                if (scm_is_false(path))
                    path = scm_from_locale_string(op->arg);  // let `load' report it
            }
            scm_call_1(scm_variable_ref(scm_c_lookup("load")), path);
            break;
        }
        case OP_FUNCALL: {
            SCM sym = scm_from_locale_symbol(op->arg);
            SCM var = scm_module_variable(scm_current_module(), sym);
            if (scm_is_false(var) || scm_is_false(scm_variable_bound_p(var)))
                scm_throw(scm_from_utf8_symbol("void-function"), scm_list_1(sym));
            call_interactively(scm_variable_ref(var));
            break;
        }
        case OP_INSERT: {
            size_t file_len = 0;
            char *buf = read_entire_file(op->arg, &file_len);
            if (!buf)
                scm_error(scm_from_utf8_symbol("file-missing"), "insert",
                          "Opening input file: No such file or directory, ~a",
                          scm_list_1(scm_from_locale_string(op->arg)), SCM_BOOL_F);
            char *text = buf;
            buf[file_len] = '\0';  // read_entire_file already terminates
            scm_call_1(scm_variable_ref(scm_c_lookup("insert")),
                       scm_from_locale_string(text));
            free(buf);
            break;
        }
        case OP_VISIT:
            scm_call_1(scm_variable_ref(scm_c_lookup("find-file")),
                       scm_from_locale_string(op->arg));
            break;
        case OP_DIRECTORY: {
            SCM var = scm_c_lookup("%load-path");
            scm_variable_set_x(var, scm_cons(scm_from_locale_string(op->arg),
                                             scm_variable_ref(var)));
            break;
        }
        case OP_KILL:
            ctx->stop = true;
            should_quit = true;
            break;
        case OP_UNKNOWN: {
            SCM msg = scm_simple_format(
                SCM_BOOL_F,
                scm_from_utf8_string("Unknown option ‘~a’"),
                scm_list_1(scm_from_utf8_string(op->arg)));
            scm_throw(scm_from_utf8_symbol("error"), scm_list_1(msg));
            break;
        }
        case OP_ARGV:
            break;  // consumed into (argv) by batch_main
        }
    }
    return SCM_UNSPECIFIED;
}

static void run_kill_glemax_hook(void) {
    run_scheme_hook("kill-glemax-hook");
}

// The headless startup path: same editor state as the GUI — buffers, faces,
// frame, window tree, Guile bindings — minus everything that needs a GPU, an
// X connection or an event loop.
static int batch_main(void) {
    trace_init();

    // Normally done inside initWindow(): without it the first keymap binding
    // from lisp/ would dereference an empty KeyChordMap.
    keymap_init(&keymap);

    Buffer *scratch_buffer;
    Buffer *minibuf;
    Buffer *messages;
    {
        TRACE_SCOPE(TRACE_BATCH_BUFS);
        scratch_buffer = buffer_create("*scratch*");
        minibuf        = buffer_create("minibuf");
        messages       = buffer_create("*Messages*");
    }
    (void)minibuf;
    (void)messages;

    {
        TRACE_SCOPE(TRACE_BATCH_FONTS);
        init_faces();
    }
    if (!face_cache) {
        fprintf(stderr, "glemax: failed to load fonts for batch mode\n");
        return 1;
    }

    // Emacs batch frames are 80x24 characters; size the frame accordingly so
    // window geometry sees realistic dimensions.
    Font *default_font  = get_face_font(get_face(FACE_DEFAULT));
    float line_height   = default_font->ascent + default_font->descent;
    float column_width  = font_get_character(default_font, ' ')->ax;
    int   width_px      = (int)(80 * column_width) + 16;  // + 8px fringe each side
    int   height_px     = (int)(25 * line_height);        // 24 text lines + minibuffer

    {
        TRACE_SCOPE(TRACE_BATCH_FRAME);
        selected_frame = create_frame(0, 0, width_px, height_px);
    }
    {
        TRACE_SCOPE(TRACE_BATCH_WM);
        wm_init(&selected_frame->wm, scratch_buffer, minibuf, 0, 0,
                width_px, height_px, line_height);
    }

    fringe_init();
    init_fringe_bindings();
    {
        TRACE_SCOPE(TRACE_BATCH_LISP);
        lisp_init();
    }

    register_call_interactively(call_interactively);
    init_draw_cache();

    // Emacs batch variables.
    scm_c_define("noninteractive", SCM_BOOL_T);
    SCM cla = SCM_EOL;
    for (int i = g_argc - 1; i >= 0; i--)
        cla = scm_cons(scm_from_locale_string(g_argv[i]), cla);
    scm_c_define("command-line-args", cla);
    scm_gc_protect_object(cla);

    SCM argv_list = SCM_EOL;
    for (int i = batch_op_count - 1; i >= 0; i--)
        if (batch_ops[i].kind == OP_ARGV)
            argv_list = scm_cons(scm_from_locale_string(batch_ops[i].arg),
                                 argv_list);
    scm_c_define("argv", argv_list);
    scm_gc_protect_object(argv_list);

    OpContext ctx = { .print_evals = false, .stop = false };
    {
        TRACE_SCOPE(TRACE_BATCH_OPS);
        scm_c_catch(SCM_BOOL_T, batch_ops_body, &ctx,
                    batch_error_handler, NULL, NULL, NULL);
    }

    run_kill_glemax_hook();
    trace_report();

    destroy_frame(selected_frame);
    destroy_all_buffers();
    free_faces();

    fflush(stdout);
    fflush(stderr);
    return should_quit ? batch_exit_code : 0;
}

bool glemax_render_frames_once(void) {
    Frame *head = frame_ring_head();
    if (!head) return false;

    // Close requests are handled before recording another frame.  Delete at
    // most one frame per tick because deletion mutates the ring we collected.
    Frame *f = head;
    do {
        if (f->oswin && obs_window_should_close(f->oswin)) {
            if (live_frame_count() <= 1) {
                should_quit = true;
                return false;
            }
            delete_frame(f);
            return live_frame_count() > 0;
        }
        f = f->next_frame;
    } while (f && f != head);

    f = head;
    do {
        if (!f->oswin || obs_window_should_close(f->oswin)) {
            f = f->next_frame;
            continue;
        }

        Frame *saved_frame = selected_frame;
        Buffer *saved_buf = current_buffer;
        size_t saved_pt = current_buffer->pt;
        ObsWindow *saved_oswin = saved_frame ? saved_frame->oswin : NULL;

        selected_frame = f;
        current_buffer = f->wm.selected->buffer;
        current_buffer->pt = f->wm.selected->point;
        obs_window_set_current(f->oswin);

        if (f->message_expiry > 0.0 && getTime() > f->message_expiry) {
            f->message_expiry = 0.0;
            message("");
        }

        TRACE_SCOPE(TRACE_FRAME);
        {
            TRACE_SCOPE(TRACE_BEGIN_FRAME);
            obs_begin_frame(f->oswin);
        }
        {
            TRACE_SCOPE(TRACE_CLEAR_BG);
            clear_background(face_cache->faces[FACE_DEFAULT]->bg);
        }
        {
            TRACE_SCOPE(TRACE_REFRESH_CFG);
            refresh_draw_config();
        }
        wm_draw(&selected_frame->wm);
        {
            TRACE_SCOPE(TRACE_END_FRAME);
            obs_end_frame(f->oswin);
        }
        trace_frame_done();

        f->wm.selected->point = current_buffer->pt;
        selected_frame = saved_frame;
        current_buffer = saved_buf;
        current_buffer->pt = saved_pt;
        obs_window_set_current(saved_oswin);
        f = f->next_frame;
    } while (f && f != head);
    return true;
}

static void inner_main (void *data, int argc, char **argv) {
    (void)data;
    (void)argc;
    (void)argv;

    if (batch_mode) {
        // Headless: no window, no Vulkan, no X11, no cursor timers.  The
        // editor data model (buffers, faces, frame, windows, Guile) is built
        // exactly as in the GUI so scripts see the same editor.
        exit(batch_main());
    }

    trace_init();
    // Glemax supplies the editor; Obsidian supplies the window and renderer.
    // Set this before initWindow so the engine does not initialize its own
    // editor assets, input handlers, or draw path.
    obs_set_editor_enabled(false);
    initWindow(sw, sh, "Glemax");
    init_cursors();
    registerMouseButtonCallback(mouse_button_callback);
    registerCursorPosCallback(cursor_pos_callback);
    registerWindowResizeCallback(window_resize_callback);
    registerWindowFocusCallback(window_focus_callback);
    registerWindowPosCallback(window_pos_callback);
    registerScrollCallback(scroll_callback);
    register_after_keychord_hook(after_keychord_hook);
    register_before_keychord_hook(before_keychord_hook);

    register_raw_key_interceptor(quoted_insert_interceptor);
    register_raw_key_interceptor(describe_key_interceptor);

    Buffer *scratch_buffer = buffer_create("*scratch*");
    Buffer *minibuf = buffer_create("minibuf");
    Buffer *messages = buffer_create("*Messages*");
    (void)messages;

    sh = context.drawExtent.height;
    sw = context.drawExtent.width;
    printf("sw: %u, sh: %u\n", sw, sh);

    // Create the one and only frame (for now)
    init_faces();
    selected_frame = create_frame(0, 0, 800, 600);
    selected_frame->oswin = context.primary;
    wm_init(&selected_frame->wm, scratch_buffer, minibuf, 0, 0, sw, sh, selected_frame->line_height);

    fringe_init();
    init_fringe_bindings();
    lisp_init();            // IMPORTANT After initializing the windowManager

    // Register the function that will be used to execute procedures bound to keys
    register_call_interactively(call_interactively);

    init_draw_cache();

    // Run the command-line ops now that every procedure is registered.  This
    // is the scripting entry point: `glemax -e '(insert "hi")'`.  GUI startup
    // evals keep printing their value, as they always have.
    {
        TRACE_SCOPE(TRACE_SETUP);
        OpContext ctx = { .print_evals = true, .stop = false };
        scm_c_catch(SCM_BOOL_T, batch_ops_body, &ctx,
                    batch_error_handler, NULL, NULL, NULL);
    }


    bool resize_pixelwise = scm_get_bool("frame-resize-pixelwise", false);
    if (!resize_pixelwise && selected_frame->oswin) {
        obs_window_set_resize_increments(selected_frame->oswin,
                                         selected_frame->column_width,
                                         selected_frame->line_height,
                                         selected_frame->left_fringe_width + selected_frame->right_fringe_width + selected_frame->column_width,
                                         selected_frame->line_height);
    }

    // Timer tracking - call timer-event-handler periodically
    double last_timer_check = getTime();

    while (!should_quit && live_frame_count() > 0) {
        // GLFW queues input and window-management callbacks.  Drain that
        // queue once per editor tick before observing close state or drawing;
        // otherwise the application renders but appears completely frozen.
        obs_poll_events();

        if (!glemax_render_frames_once()) break;

        // Process timers every second
        double now = getTime();
        if (now - last_timer_check >= 1.0) {
            last_timer_check = now;
            call_scheme_procedure("timer-event-handler");
        }
    }

    // Run kill-glemax-hook before cleanup
    run_kill_glemax_hook();

    trace_report();

    // Every frame tears down its own OS window; batch frames have none.
    while (live_frame_count() > 0) {
        Frame *f = frame_ring_head();
        destroy_frame(f);
    }
    destroy_all_buffers();
    // Font atlases submit asynchronous uploads too.  Drain those submissions
    // before free_faces destroys their VkImages; otherwise the later cleanup
    // pump can submit command buffers that reference already-dead images.
    texture_pool_wait_for_uploads(&context);
    free_faces();
    cleanup(&context);
}

int main(int argc, char **argv) {
    // Strip our own options so Guile does not try to interpret them.
    char **filtered = calloc((size_t)argc + 1, sizeof *filtered);
    if (!filtered) {
        fprintf(stderr, "%s: out of memory\n", argv[0]);
        return 1;
    }
    int filtered_argc = parse_command_line(argc, argv, filtered);

    batch_mode = opt_batch;
    g_argc = argc;
    g_argv = argv;

    if (batch_mode) {
        // Hermeticity: Guile must not write bytecode caches (or print compile
        // chatter) on a CI machine.  Left alone when the user set it.
        setenv("GUILE_AUTO_COMPILE", "0", 0);
    }

    scm_boot_guile (filtered_argc, filtered, inner_main, 0);
    return 0;
}
