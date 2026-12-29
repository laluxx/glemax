#include "fontify.h"
#include "line_numbers.h"
#include "wm.h"
#include "narrow.h"
#include "buffer.h"
#include "edit.h"
#include "faces.h"
#include "frame.h"
#include "lisp.h"
#include "minibuf.h"
#include "modeline.h"
#include "trace.h"
#include <limits.h>
#include <stdlib.h>
#include <string.h>

static Lisp window_type;
static uint64_t scroll_cache_fast_hit_count;
static uint64_t scroll_visibility_fast_hit_count;
static uint64_t scroll_layout_generation = 1;

static float window_modeline_height(Window *win, float height) {
  if (!win || win->is_minibuffer || !modeline_format_visible(win->buffer))
    return 0.0f;
  return height > 0.0f ? height : selected_frame->line_height;
}

/* The height of WIN with its header line, which is above what `height' is. */
static float window_full_height(const Window *win) {
  return win->height + win->header_height;
}

static void set_window_height(Window *win, float height) {
  win->height = height;
  win->header_height = 0.0f;
}

static bool header_line_visible(Window *win) {
  return is_leaf_window(win) && !win->is_minibuffer &&
         header_line_format_visible(win->buffer);
}

/* Give WIN the room of its header line, or take that back. */
static void fit_header_line(Window *win) {
  set_window_height(win, window_full_height(win));
  if (header_line_visible(win) &&
      win->height > 2.0f * selected_frame->line_height) {
    win->header_height = selected_frame->line_height;
    win->height -= win->header_height;
  }
}

/* A header line can come and go with a variable. */
static void fit_header_lines(void) {
  Window *leaves[MAX_LEAF_WINDOWS];
  int count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);
  for (int i = 0; i < count; i++)
    if (header_line_visible(leaves[i]) != (leaves[i]->header_height > 0.0f)) {
      fit_header_line(leaves[i]);
      scroll_layout_generation++;
    }
}

void wm_reset_scroll_profile(void) {
  scroll_cache_fast_hit_count = 0;
  scroll_visibility_fast_hit_count = 0;
}

uint64_t wm_scroll_cache_fast_hits(void) { return scroll_cache_fast_hit_count; }

uint64_t wm_scroll_visibility_fast_hits(void) {
  return scroll_visibility_fast_hit_count;
}

void init_window_type(const char *name) {
  window_type = lisp_from_utf8_symbol(name);
  lisp_gc_protect_object(window_type);
}

Lisp get_or_make_window_object(Window *window) {
  return window ? lisp_intern_host_ref("window", window,
                                       window->foreign_generation)
                : lisp_own(LISP_NIL);
}

Window *lisp_to_window(Lisp object) {
  return lisp_foreign_object_ref(object, 0);
}

Lisp window_p(Lisp object) {
  return lisp_from_bool(LISP_IS_A_P(object, window_type));
}

bool window_live_object_p(Lisp object) {
  if (!LISP_IS_A_P(object, window_type))
    return false;
  Window *window = lisp_to_window(object);
  uint64_t generation = (uint64_t)(uintptr_t)lisp_foreign_object_ref(object, 1);
  return window && foreign_lifetime_is_live(window, generation);
}

void forget_window_object(Window *window) {
  if (window)
    foreign_lifetime_unregister(window, window->foreign_generation);
}

#define DEFAULT_SPLIT_RATIO 0.5f
#define SPLIT_RATIO_MIN 0.1f
#define SPLIT_RATIO_MAX 0.9f

// Clamp a split ratio to the range the layout code is willing to render.
// Written with negated comparisons so that NaN (which fails every ordinary
// comparison) collapses to the minimum instead of poisoning the geometry.
static float clamp_split_ratio(float r) {
  if (!(r >= SPLIT_RATIO_MIN))
    return SPLIT_RATIO_MIN;
  if (r > SPLIT_RATIO_MAX)
    return SPLIT_RATIO_MAX;
  return r;
}

// Fraction of `total` that `part` should occupy, clamped and safe to call
// with a zero/degenerate total (returns the 50/50 default).
static float part_ratio(float part, float total) {
  if (!(total > 0.0f))
    return DEFAULT_SPLIT_RATIO;
  return clamp_split_ratio(part / total);
}

static bool debug_them_windows = false;

Window *window_create(Window *parent, Buffer *buffer) {
  Window *win = (Window *)calloc(1, sizeof(Window));
  if (!win)
    return NULL;
  win->foreign_generation = foreign_lifetime_register(win);

  win->parent = parent;
  win->buffer = buffer;
  if (parent)
    memcpy(win->history, parent->history, sizeof(win->history));
  win->split_type = SPLIT_NONE;
  win->split_ratio = DEFAULT_SPLIT_RATIO;
  win->is_selected = false;
  win->is_minibuffer = false;

  win->point = 0;
  return win;
}

static void remember_shown(Window *window, const Buffer *buffer) {
  uint64_t moved = buffer->foreign_generation;
  for (int i = 0; i < WINDOW_HISTORY; i++) {
    uint64_t next = window->history[i];
    window->history[i] = moved;
    if (!next || next == buffer->foreign_generation)
      break;
    moved = next;
  }
}

void window_show_buffer(Window *window, Buffer *buffer) {
  Buffer *shown = window->buffer;
  if (shown == buffer)
    return;
  Window *selected = selected_frame ? selected_frame->wm.selected : NULL;
  if (shown) {
    remember_shown(window, shown);
    shown->last_scrollx = window->scrollx;
    shown->last_scrolly = window->scrolly;
    if (!selected || selected->buffer != shown)
      shown->pt = window->point;
  }
  size_t length = rope_char_length(buffer->rope);
  window->buffer = buffer;
  window->point = buffer->pt < length ? buffer->pt : length;
  window->scrollx = buffer->last_scrollx;
  window->scrolly = buffer->last_scrolly;
  window->wheel_scroll_remainder = 0;
  window->scroll_cursor_valid = false;
  if (window == selected)
    buffer_note_visited(buffer);
}

void window_destroy(Window *win) {
  if (!win)
    return;

  // Recursively destroy children
  if (win->left)
    window_destroy(win->left);
  if (win->right)
    window_destroy(win->right);

  // NOTE: We don't destroy the buffer here. Every window allocation is
  // registered with the foreign-lifetime table, so every destruction path
  // must invalidate wrappers before releasing memory.
  forget_window_object(win);
  render_plan_dispose(&win->render_plan);
  free(win);
}

bool is_leaf_window(Window *win) {
  return win && win->split_type == SPLIT_NONE;
}

bool is_minibuffer_window(Window *win) { return win && win->is_minibuffer; }

void wm_init(WindowManager *wm, Buffer *initial_buffer, Buffer *minibuffer,
             float x, float y, float width, float height, float line_height) {

  float minibuffer_height = line_height;

  wm->minibuffer_window = window_create(NULL, minibuffer);
  wm->minibuffer_window->is_minibuffer = true;
  wm->minibuffer_window->x = x;
  wm->minibuffer_window->y = y;
  wm->minibuffer_window->scrollx = x;
  wm->minibuffer_window->scrolly = y;
  wm->minibuffer_window->width = width;
  wm->minibuffer_window->height = minibuffer_height;

  // Create root window (adjusted for minibuffer)
  wm->root = window_create(NULL, initial_buffer);
  if (!wm->root)
    return;

  wm->root->x = x;
  wm->root->y = y + minibuffer_height;
  wm->root->width = width;
  set_window_height(wm->root, height - minibuffer_height);
  wm->root->is_selected = true;

  wm->selected = wm->root;
  wm->window_count = 1;
  wm->minibuffer_active = false;
  wm->minibuffer_grown_height = 0.0f;
}

void wm_cleanup(WindowManager *wm) {
  if (wm->root) {
    window_destroy(wm->root);
    wm->root = NULL;
  }
  if (wm->minibuffer_window) {
    // The window is ours to free; its buffer is not.  Buffers are global
    // objects shared between frames (two frames may both show *scratch*)
    // and are torn down by destroy_all_buffers().
    window_destroy(wm->minibuffer_window);
    wm->minibuffer_window = NULL;
  }
  wm->selected = NULL;
  wm->window_count = 0;
}

// Collect all leaf windows in left-to-right, top-to-bottom order.
// Never includes the minibuffer; see gather_leaf_windows() for that.
int collect_leaf_windows(Window *win, Window **leaves, int max) {
  if (!win || max <= 0)
    return 0;

  if (is_leaf_window(win)) {
    leaves[0] = win;
    return 1;
  }
  int n = collect_leaf_windows(win->left, leaves, max);
  if (n < max)
    n += collect_leaf_windows(win->right, leaves + n, max - n);
  return n;
}

// Same as collect_leaf_windows() on the selected frame's root, plus the
// minibuffer when it is active.
static int gather_leaf_windows(Window **leaves, int max) {
  if (!selected_frame || !selected_frame->wm.root)
    return 0;
  int count = collect_leaf_windows(selected_frame->wm.root, leaves, max);
  if (selected_frame->wm.minibuffer_active &&
      selected_frame->wm.minibuffer_window && count < max)
    leaves[count++] = selected_frame->wm.minibuffer_window;
  return count;
}

int count_windows() {
  if (!selected_frame->wm.root)
    return 0;

  Window *leaves[MAX_LEAF_WINDOWS];
  return collect_leaf_windows(selected_frame->wm.root, leaves,
                              MAX_LEAF_WINDOWS);
}

// Step `delta` leaves around the cycle; delta may be negative.
static Window *cycle_window(Window *current, int delta) {
  if (!current || !selected_frame->wm.root)
    return NULL;

  Window *leaves[MAX_LEAF_WINDOWS];
  int count = gather_leaf_windows(leaves, MAX_LEAF_WINDOWS);

  if (count <= 1)
    return current;

  // Find current window in the list
  for (int i = 0; i < count; i++) {
    if (leaves[i] == current) {
      int next = (i + delta) % count;
      return leaves[next < 0 ? next + count : next]; // Wrap
    }
  }

  return leaves[0]; // Fallback
}

Window *next_window(Window *current) { return cycle_window(current, 1); }

Window *previous_window(Window *current) { return cycle_window(current, -1); }

void other_window() {
  selected_frame->wm.selected->point = current_buffer->pt;

  Window *original = selected_frame->wm.selected;
  Window *target = selected_frame->wm.selected;

  int arg = get_prefix_arg();
  // An absent prefix reads back as 0, which used to walk zero windows and
  // always report "No other window to select". Treat 0 as a single forward
  // step; an explicit N still walks N windows in that direction.
  int count = arg == 0 ? 1 : abs(arg);
  bool forward = arg >= 0;

  for (int i = 0; i < count; i++) {
    target = forward ? next_window(target) : previous_window(target);
  }

  if (target == original) {
    message("No other window to select");
    return;
  }

  if (target && target != selected_frame->wm.selected) {
    selected_frame->wm.selected->is_selected = false;
    target->is_selected = true;
    selected_frame->wm.selected = target;

    // Use set_buffer instead of direct assignment
    set_buffer(target->buffer);
    current_buffer->pt = target->point;
  }

  if (debug_them_windows)
    debug_print_windows();
}

static int count_window_nodes(Window *win) {
  if (!win)
    return 0;
  if (is_leaf_window(win))
    return 1;
  return 1 + count_window_nodes(win->left) + count_window_nodes(win->right);
}

static void save_window_recursive(Window *win, WindowSnapshot *snapshots,
                                  int *count, int my_index) {
  if (!win)
    return;

  snapshots[my_index].split_type = win->split_type;
  snapshots[my_index].split_ratio = win->split_ratio;
  snapshots[my_index].buffer = win->buffer;
  snapshots[my_index].point = win->point;
  snapshots[my_index].is_selected = win->is_selected;
  snapshots[my_index].scrollx = win->scrollx;
  snapshots[my_index].scrolly = win->scrolly;
  snapshots[my_index].wheel_scroll_remainder = win->wheel_scroll_remainder;

  if (is_leaf_window(win)) {
    snapshots[my_index].left_index = -1;
    snapshots[my_index].right_index = -1;
  } else {
    // Reserve slots for children
    int left_idx = (*count)++;
    int right_idx = (*count)++;

    snapshots[my_index].left_index = left_idx;
    snapshots[my_index].right_index = right_idx;

    // Recursively save children
    save_window_recursive(win->left, snapshots, count, left_idx);
    save_window_recursive(win->right, snapshots, count, right_idx);
  }
}

WindowConfiguration save_window_configuration() {
  WindowConfiguration config = {0};

  // Size the snapshot array to the actual tree: a split window contributes
  // three nodes, so a fixed-size array can overflow on deep trees.
  int needed = count_window_nodes(selected_frame->wm.root);
  if (needed < 1)
    needed = 1;
  config.windows =
      (WindowSnapshot *)calloc((size_t)needed, sizeof(WindowSnapshot));
  if (!config.windows)
    return config;
  config.count = 1; // Start with root at index 0
  config.root_index = 0;

  // Save root geometry
  config.root_x = selected_frame->wm.root->x;
  config.root_y = selected_frame->wm.root->y;
  config.root_width = selected_frame->wm.root->width;
  config.root_height = selected_frame->wm.root->height;

  save_window_recursive(selected_frame->wm.root, config.windows, &config.count,
                        0);

  return config;
}

Window *restore_window_recursive(WindowSnapshot *snapshots, int index,
                                 Window *parent) {
  if (index < 0)
    return NULL;

  WindowSnapshot *snap = &snapshots[index];
  Window *win = window_create(parent, snap->buffer);

  win->split_type = snap->split_type;
  win->split_ratio = snap->split_ratio;
  win->point = snap->point;
  win->is_selected = snap->is_selected;
  win->scrollx = snap->scrollx;
  win->scrolly = snap->scrolly;
  win->wheel_scroll_remainder = snap->wheel_scroll_remainder;

  if (snap->left_index >= 0) {
    win->left = restore_window_recursive(snapshots, snap->left_index, win);
  }
  if (snap->right_index >= 0) {
    win->right = restore_window_recursive(snapshots, snap->right_index, win);
  }

  return win;
}

void restore_window_configuration(WindowConfiguration *config) {
  if (!config->windows)
    return;

  // Destroy current window tree
  if (selected_frame->wm.root) {
    window_destroy(selected_frame->wm.root);
  }

  // Restore from snapshot
  selected_frame->wm.root =
      restore_window_recursive(config->windows, config->root_index, NULL);

  /* The snapshot preserves topology and per-window state, but its root
   * rectangle belongs to the moment the minibuffer was entered.  A native
   * resize can happen while the minibuffer is active, so rebasing the
   * restored tree on the frame's current client rectangle is essential. */
  float minibuffer_height = selected_frame->line_height;
  if (selected_frame->wm.minibuffer_window) {
    selected_frame->wm.minibuffer_window->x = 0;
    selected_frame->wm.minibuffer_window->y = 0;
    selected_frame->wm.minibuffer_window->width = selected_frame->width;
    selected_frame->wm.minibuffer_window->height = minibuffer_height;
  }
  selected_frame->wm.root->x = 0;
  selected_frame->wm.root->y = minibuffer_height;
  selected_frame->wm.root->width = selected_frame->width;
  set_window_height(selected_frame->wm.root, selected_frame->height - minibuffer_height);

  // Find selected window
  Window *leaves[MAX_LEAF_WINDOWS];
  int count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  selected_frame->wm.selected = NULL;
  for (int i = 0; i < count; i++) {
    if (leaves[i]->is_selected) {
      selected_frame->wm.selected = leaves[i];
      break;
    }
  }

  if (!selected_frame->wm.selected && count > 0) {
    selected_frame->wm.selected = leaves[0];
    selected_frame->wm.selected->is_selected = true;
  }

  selected_frame->wm.window_count = count;

  set_buffer(selected_frame->wm.selected->buffer);
  current_buffer->pt = selected_frame->wm.selected->point;

  wm_recalculate_layout();
}

void free_window_configuration(WindowConfiguration *config) {
  if (config->windows) {
    free(config->windows);
    config->windows = NULL;
  }
  config->count = 0;
}

/* The part of WIN that its right (or bottom) child gets. */
static float second_child_ratio(const Window *win) {
  bool vertical = win->split_type == SPLIT_VERTICAL;
  float total = vertical ? win->width : win->height;
  float ratio = vertical ? 1.0f - win->split_ratio : win->split_ratio;
  if (total <= 0.0f)
    return ratio;
  if (win->right && win->right->fixed_size > 0.0f)
    ratio = win->right->fixed_size / total;
  else if (win->left && win->left->fixed_size > 0.0f)
    ratio = 1.0f - win->left->fixed_size / total;
  return ratio < 0.0f ? 0.0f : ratio > 1.0f ? 1.0f : ratio;
}

void recalculate_window_geometry(Window *win) {
  if (!win)
    return;
  fit_header_line(win);
  if (is_leaf_window(win))
    return;

  float ratio = second_child_ratio(win);
  if (win->split_type == SPLIT_VERTICAL) {
    /* Text is only sharp on whole pixels. */
    float right = roundf(win->width * ratio), left = win->width - right;
    float split_x = win->x + left;

    if (win->left) {
      win->left->x = win->x;
      win->left->y = win->y;
      win->left->width = left;
      set_window_height(win->left, win->height);
      recalculate_window_geometry(win->left);
    }

    if (win->right) {
      win->right->x = split_x;
      win->right->y = win->y;
      win->right->width = right;
      set_window_height(win->right, win->height);
      recalculate_window_geometry(win->right);
    }
  } else if (win->split_type == SPLIT_HORIZONTAL) {
    float bottom = roundf(win->height * ratio);
    float split_y = win->y + bottom;

    if (win->left) { // Top window
      win->left->x = win->x;
      win->left->y = split_y;
      win->left->width = win->width;
      set_window_height(win->left, win->height - bottom);
      recalculate_window_geometry(win->left);
    }

    if (win->right) { // Bottom window
      win->right->x = win->x;
      win->right->y = win->y;
      win->right->width = win->width;
      set_window_height(win->right, bottom);
      recalculate_window_geometry(win->right);
    }
  }
}

void wm_recalculate_layout() {
  scroll_layout_generation++;
  if (selected_frame->wm.root) {
    recalculate_window_geometry(selected_frame->wm.root);
    /* printf("Recalculated layout\n"); */
  }
}

void debug_print_windows() {
  Window *leaves[MAX_LEAF_WINDOWS];
  int count = gather_leaf_windows(leaves, MAX_LEAF_WINDOWS);

  printf("=== Window Order (count=%d) ===\n", count);
  for (int i = 0; i < count; i++) {
    printf("  [%d] Window at (%.0f, %.0f) size (%.0f x %.0f) %s\n", i,
           leaves[i]->x, leaves[i]->y, leaves[i]->width, leaves[i]->height,
           leaves[i]->is_selected ? "[SELECTED]" : "");
  }
  if (selected_frame->wm.minibuffer_window) {
    printf("  [M] Minibuffer at (%.0f, %.0f) size (%.0f x %.0f) %s %s\n",
           selected_frame->wm.minibuffer_window->x,
           selected_frame->wm.minibuffer_window->y,
           selected_frame->wm.minibuffer_window->width,
           selected_frame->wm.minibuffer_window->height,
           selected_frame->wm.minibuffer_window->is_selected ? "[SELECTED]"
                                                             : "",
           selected_frame->wm.minibuffer_active ? "[ACTIVE]" : "[INACTIVE]");
  }
  printf("Selected window: (%.0f, %.0f)\n\n", selected_frame->wm.selected->x,
         selected_frame->wm.selected->y);
}

// TODO Handle ARG
void split_window_below() {
  if (!is_leaf_window(selected_frame->wm.selected))
    return;
  if (is_minibuffer_window(selected_frame->wm.selected)) {
    message("Attempt to split minibuffer window");
    return;
  }

  if (selected_frame->wm.selected->height < MIN_WINDOW_SIZE * 2)
    return;

  Window *top = window_create(selected_frame->wm.selected, current_buffer);
  Window *bottom = window_create(selected_frame->wm.selected, current_buffer);

  if (!top || !bottom) {
    if (top)
      window_destroy(top);
    if (bottom)
      window_destroy(bottom);
    return;
  }

  top->point = selected_frame->wm.selected->point;
  bottom->point = selected_frame->wm.selected->point;
  top->scrollx = selected_frame->wm.selected->scrollx;
  top->scrolly = selected_frame->wm.selected->scrolly;
  bottom->scrollx = selected_frame->wm.selected->scrollx;
  bottom->scrolly = selected_frame->wm.selected->scrolly;

  selected_frame->wm.selected->is_selected = false;
  selected_frame->wm.selected->split_type = SPLIT_HORIZONTAL;
  selected_frame->wm.selected->left = top;
  selected_frame->wm.selected->right = bottom;

  top->is_selected = true;
  selected_frame->wm.selected = top;
  current_buffer = top->buffer;
  current_buffer->pt = top->point;

  selected_frame->wm.window_count++;
  wm_recalculate_layout();

  // NOTE The top window is already scrolled
  // Because it’s the active window
  update_window_scroll(bottom);

  if (debug_them_windows)
    debug_print_windows();
}

// NOTE Emacs seem to check if any new wraped lines occur
// and adds a scroll offset to compesate so the current window doesn’t move down
// when splitting
// TODO Handle ARG
void split_window_right() {
  if (!is_leaf_window(selected_frame->wm.selected))
    return;
  if (is_minibuffer_window(selected_frame->wm.selected)) {
    message("Attempt to split minibuffer window");
    return;
  }

  if (selected_frame->wm.selected->width < MIN_WINDOW_SIZE * 2)
    return;

  Window *left = window_create(selected_frame->wm.selected, current_buffer);
  Window *right = window_create(selected_frame->wm.selected, current_buffer);

  if (!left || !right) {
    if (left)
      window_destroy(left);
    if (right)
      window_destroy(right);
    return;
  }

  left->point = selected_frame->wm.selected->point;
  right->point = selected_frame->wm.selected->point;
  left->scrollx = selected_frame->wm.selected->scrollx;
  left->scrolly = selected_frame->wm.selected->scrolly;
  right->scrollx = selected_frame->wm.selected->scrollx;
  right->scrolly = selected_frame->wm.selected->scrolly;

  selected_frame->wm.selected->split_type = SPLIT_VERTICAL;
  selected_frame->wm.selected->left = left;
  selected_frame->wm.selected->right = right;

  left->is_selected = true;
  selected_frame->wm.selected = left;

  selected_frame->wm.window_count++;
  wm_recalculate_layout();
  if (debug_them_windows)
    debug_print_windows();
}

Window *split_frame(WindowSide side, Buffer *buffer) {
  WindowManager *wm = &selected_frame->wm;
  Window *root = wm->root;
  Window *parent = window_create(NULL, root->buffer);
  Window *made = window_create(parent, buffer);
  if (!parent || !made) {
    window_destroy(parent);
    window_destroy(made);
    return NULL;
  }
  bool first = side == WINDOW_ABOVE || side == WINDOW_LEFT;
  parent->split_type = side == WINDOW_BELOW || side == WINDOW_ABOVE
                           ? SPLIT_HORIZONTAL
                           : SPLIT_VERTICAL;
  parent->left = first ? made : root;
  parent->right = first ? root : made;
  parent->x = root->x;
  parent->y = root->y;
  parent->width = root->width;
  set_window_height(parent, window_full_height(root));
  root->parent = parent;
  wm->root = parent;
  wm->window_count++;
  wm_recalculate_layout();
  return made;
}

void window_fix_lines(Window *window, int lines) {
  window->fixed_size = (float)lines * selected_frame->line_height;
  wm_recalculate_layout();
}

void window_fix_columns(Window *window, int columns) {
  window->fixed_size = (float)columns * (float)selected_frame->column_width +
                       selected_frame->left_fringe_width +
                       selected_frame->right_fringe_width;
  wm_recalculate_layout();
}

/* SIZE lines and one for the mode line; half of the frame if SIZE is 0. */
Window *split_root_window_below(int size) {
  Window *window = split_frame(WINDOW_BELOW, current_buffer);
  if (window && size) {
    float height = (fabsf((float)size) + 1.0f) * selected_frame->line_height;
    window->parent->split_ratio = part_ratio(height, window->parent->height);
    wm_recalculate_layout();
  }
  return window;
}

void fit_window_to_buffer(Window *win) {
  if (!win || !win->buffer)
    return;

  // Count lines in the buffer
  int line_count = 0;
  size_t buf_len = rope_char_length(win->buffer->rope);
  for (size_t i = 0; i < buf_len; i++) {
    char c;
    rope_copy_chars(win->buffer->rope, i, 1, &c, 1);
    if (c == '\n')
      line_count++;
  }
  if (buf_len > 0) {
    char last;
    rope_copy_chars(win->buffer->rope, buf_len - 1, 1, &last, 1);
    if (last != '\n')
      line_count++;
  }

  if (line_count < 3)
    line_count = 3;

  float desired_height =
      (line_count + (modeline_format_visible(win->buffer) ? 1 : 0)) *
          selected_frame->line_height +
      win->header_height;

  Window *parent = win->parent;
  if (!parent || parent->split_type != SPLIT_HORIZONTAL)
    return;

  float total_height = parent->height;
  float split_ratio = part_ratio(desired_height, total_height);

  // In SPLIT_HORIZONTAL: right=bottom gets split_ratio, left=top gets
  // (1-split_ratio) So if win is the TOP (left) child, we need to invert
  if (parent->left == win) {
    parent->split_ratio = 1.0f - split_ratio;
  } else {
    parent->split_ratio = split_ratio;
  }

  wm_recalculate_layout();
}

// TODO Implement window_splittable_p and use it in those function
bool window_try_horizontal_split(Window *win) {
  if (is_minibuffer_window(win)) {
    return false;
  }

  // Get split-height-threshold (for horizontal splits)
  Lisp threshold_var = lisp_c_lookup("split-height-threshold");
  if (lisp_is_false(threshold_var)) {
    return false;
  }

  Lisp threshold_val = lisp_variable_ref(threshold_var);
  if (!lisp_is_integer(threshold_val)) {
    return false;
  }

  size_t split_height_threshold = lisp_to_size_t(threshold_val);
  size_t height_in_lines = (size_t)(win->height / selected_frame->line_height);

  if (split_height_threshold > 0 && height_in_lines < split_height_threshold) {
    return false;
  }

  if (win->height < MIN_WINDOW_SIZE * 2) {
    return false;
  }

  split_window_below(); // Horizontal split = top/bottom
  return true;
}

bool window_try_vertical_split(Window *win) {
  if (is_minibuffer_window(win)) {
    return false;
  }

  // Get split-width-threshold (for vertical splits)
  Lisp threshold_var = lisp_c_lookup("split-width-threshold");
  if (lisp_is_false(threshold_var)) {
    return false;
  }

  Lisp threshold_val = lisp_variable_ref(threshold_var);
  if (!lisp_is_integer(threshold_val)) {
    return false;
  }

  size_t split_width_threshold = lisp_to_size_t(threshold_val);
  size_t width_in_cols = (size_t)(win->width / selected_frame->column_width);

  if (split_width_threshold > 0 && width_in_cols < split_width_threshold) {
    return false;
  }

  if (win->width < MIN_WINDOW_SIZE * 2) {
    return false;
  }

  split_window_right(); // Vertical split = left/right
  return true;
}

Window *split_window_sensibly() {
  Window *win = selected_frame->wm.selected;

  // Get split-window-preferred-direction
  Lisp direction_var = lisp_c_lookup("split-window-preferred-direction");
  Lisp direction = lisp_variable_ref(direction_var);

  bool try_horizontal_first = false; // horizontal = top/bottom

  if (lisp_is_symbol(direction)) {
    static Lisp s_horizontal = 0, s_longest = 0;
    Lisp horizontal_sym = lisp_cached_symbol(&s_horizontal, "horizontal");
    Lisp longest_sym = lisp_cached_symbol(&s_longest, "longest");

    if (lisp_is_eq(direction, horizontal_sym)) {
      try_horizontal_first = true; // Try top/bottom first
    } else if (lisp_is_eq(direction, longest_sym)) {
      // For 'longest, split along longest dimension
      // If width > height, split vertically (left/right)
      // If height > width, split horizontally (top/bottom)
      try_horizontal_first = (selected_frame->height > selected_frame->width);
    }
    // Default (vertical) means try_horizontal_first = false
  }

  bool success = false;

  if (try_horizontal_first) {
    // Try horizontal (top/bottom) first, then vertical (left/right)
    if (window_try_horizontal_split(win)) {
      success = true;
    } else if (window_try_vertical_split(win)) {
      success = true;
    }
  } else {
    // Try vertical (left/right) first, then horizontal (top/bottom)
    if (window_try_vertical_split(win)) {
      success = true;
    } else if (window_try_horizontal_split(win)) {
      success = true;
    }
  }

  // Last resort: if this is the only window, try horizontal split (top/bottom)
  // disregarding split-height-threshold
  if (!success && selected_frame->wm.window_count == 1 &&
      !is_minibuffer_window(win)) {
    if (win->height >= MIN_WINDOW_SIZE * 2) {
      split_window_below();
      success = true;
    }
  }

  if (!success) {
    message("Window too small to split");
    return NULL;
  }

  // Return the newly created window (which is now selected)
  return selected_frame->wm.selected;
}

// TODO Doesn't support display-buffer-alist yet (that's a lot more complex)
// TODO Doesn't support ACTION argument yet
Window *display_buffer(Buffer *buffer) {
  if (!buffer)
    return NULL;

  // 1. If buffer is already displayed in a window, return that window
  Window *leaves[MAX_LEAF_WINDOWS];
  int count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  for (int i = 0; i < count; i++) {
    if (leaves[i]->buffer == buffer) {
      return leaves[i];
    }
  }

  // 2. Buffer not displayed, need to find/create a window for it
  Window *original_selected = selected_frame->wm.selected;
  Window *target_window = NULL;

  // Get the split-window-preferred-function variable
  Lisp split_func_var = lisp_c_lookup("split-window-preferred-function");
  Lisp split_func_sym = lisp_variable_ref(split_func_var);

  // The variable contains a quoted symbol, so look up the actual function
  if (lisp_is_symbol(split_func_sym)) {
    // Convert symbol to C string
    char *func_name =
        lisp_to_locale_string(lisp_symbol_to_string(split_func_sym));
    Lisp actual_func_var = lisp_c_lookup(func_name);
    Lisp actual_func = lisp_variable_ref(actual_func_var);
    free(func_name);

    if (lisp_is_true(lisp_procedure_p(actual_func))) {
      // Call the function (e.g., split-window-sensibly)
      Lisp result = lisp_call_0(actual_func);

      // Check if it returned a window (not #f)
      if (lisp_is_true(result)) {
        // Split succeeded - use the OTHER window (next-window)
        target_window = next_window(selected_frame->wm.selected);
      }
    }
  }

  // If split failed, use next window
  if (!target_window) {
    target_window = next_window(original_selected);
  }

  // Display buffer in target window
  window_show_buffer(target_window, buffer);

  // Keep original selection
  current_buffer = original_selected->buffer;
  current_buffer->pt = original_selected->point;

  return target_window;
}

void remove_window(Window *window) {
  WindowManager *wm = &selected_frame->wm;
  Window *parent = window->parent;
  if (!parent)
    return;
  Window *sibling = parent->left == window ? parent->right : parent->left;
  if (!sibling)
    return;
  bool selected = wm->selected == window;
  if (wm->previous_window == window)
    wm->previous_window = NULL;

  window_destroy(window);
  sibling->parent = parent->parent;
  if (!parent->parent)
    wm->root = sibling;
  else if (parent->parent->left == parent)
    parent->parent->left = sibling;
  else
    parent->parent->right = sibling;
  sibling->x = parent->x;
  sibling->y = parent->y;
  sibling->width = parent->width;
  set_window_height(sibling, window_full_height(parent));
  sibling->fixed_size = parent->fixed_size;
  parent->left = parent->right = NULL;
  window_destroy(parent);
  wm->window_count--;

  if (selected) {
    Window *leaves[MAX_LEAF_WINDOWS];
    if (collect_leaf_windows(sibling, leaves, MAX_LEAF_WINDOWS) > 0) {
      leaves[0]->is_selected = true;
      wm->selected = leaves[0];
      set_buffer(leaves[0]->buffer);
      current_buffer->pt = leaves[0]->point;
    }
  }
  wm_recalculate_layout();
}

void delete_window() {
  Window *window = selected_frame->wm.selected;
  if (!window->parent || selected_frame->wm.window_count <= 1 ||
      is_minibuffer_window(window)) {
    message("Attempt to delete minibuffer or sole ordinary window");
    return;
  }
  remove_window(window);
}

void delete_other_windows() {
  if (is_minibuffer_window(selected_frame->wm.selected)) {
    message("Can’t expand minibuffer to full frame");
    return;
  }
  if (selected_frame->wm.window_count <= 1)
    return;

  float x = selected_frame->wm.root->x;
  float y = selected_frame->wm.root->y;
  float width = selected_frame->wm.root->width;
  float height = selected_frame->wm.root->height;

  window_destroy(selected_frame->wm.root);

  selected_frame->wm.root = window_create(NULL, current_buffer);
  selected_frame->wm.root->x = x;
  selected_frame->wm.root->y = y;
  selected_frame->wm.root->width = width;
  set_window_height(selected_frame->wm.root, height);
  selected_frame->wm.root->is_selected = true;

  selected_frame->wm.selected = selected_frame->wm.root;
  selected_frame->wm.window_count = 1;
  current_buffer = current_buffer;
}

static void set_second_child_ratio(Window *win, float share) {
  share = clamp_split_ratio(share);
  win->split_ratio = win->split_type == SPLIT_VERTICAL ? 1.0f - share : share;
}

/* How many windows are next to each other along the splits of KIND. */
static int windows_along(const Window *win, SplitType kind) {
  return is_leaf_window((Window *)win) || win->split_type != kind
             ? 1
             : windows_along(win->left, kind) + windows_along(win->right, kind);
}

static void balance_recursive(Window *win) {
  if (!win || is_leaf_window(win))
    return;
  int second = windows_along(win->right, win->split_type);
  int all = second + windows_along(win->left, win->split_type);
  set_second_child_ratio(win, (float)second / (float)all);
  balance_recursive(win->left);
  balance_recursive(win->right);
}

void balance_windows() {
  balance_recursive(selected_frame->wm.root);
  wm_recalculate_layout();
}

// TODO Doesn’t behave like emacs and we should support ARG
/* Make the selected window DELTA pixels larger along the splits of KIND,
 * taking the room from its nearest sibling there. */
static bool resize_selected_window(SplitType kind, float delta) {
  Window *child = selected_frame->wm.selected;
  if (is_minibuffer_window(child))
    return false;
  while (child->parent && child->parent->split_type != kind)
    child = child->parent;
  Window *parent = child->parent;
  float total = !parent                   ? 0
                : kind == SPLIT_VERTICAL ? parent->width
                                          : parent->height;
  if (total <= 0)
    return false;
  bool second = parent->right == child;
  float share = second_child_ratio(parent) + (second ? delta : -delta) / total;
  parent->left->fixed_size = parent->right->fixed_size = 0;
  set_second_child_ratio(parent, share);
  wm_recalculate_layout();
  return true;
}

bool window_resize_lines(int lines) {
  return resize_selected_window(SPLIT_HORIZONTAL,
                                (float)lines * selected_frame->line_height);
}

bool window_resize_columns(int columns) {
  return resize_selected_window(SPLIT_VERTICAL,
                                (float)columns * selected_frame->column_width);
}

/* Lay the windows of the frame out the other way: side by side for one above
 * the other (TRANSPOSE), or the parts of splits of KIND in the other order. */
static void rearrange(Window *window, bool transpose, SplitType kind) {
  if (!window || is_leaf_window(window))
    return;
  float share = second_child_ratio(window);
  if (transpose) {
    window->split_type =
        window->split_type == SPLIT_VERTICAL ? SPLIT_HORIZONTAL : SPLIT_VERTICAL;
    set_second_child_ratio(window, share);
  } else if (window->split_type == kind) {
    Window *left = window->left;
    window->left = window->right;
    window->right = left;
    set_second_child_ratio(window, 1.0f - share);
  }
  rearrange(window->left, transpose, kind);
  rearrange(window->right, transpose, kind);
}

void window_layout_transpose(void) {
  rearrange(selected_frame->wm.root, true, SPLIT_NONE);
  wm_recalculate_layout();
}

void window_layout_flip(bool horizontal) {
  rearrange(selected_frame->wm.root, false,
            horizontal ? SPLIT_VERTICAL : SPLIT_HORIZONTAL);
  wm_recalculate_layout();
}

/* The face of SPAN over the mode line's own, or that one alone. */
static Face *mode_line_face(const ModeLineSpan *span, int base, bool hovered) {
  int ids[3], count = 0;
  if (span && hovered && span->mouse_face_id >= 0)
    ids[count++] = span->mouse_face_id;
  if (span && span->face_id >= 0)
    ids[count++] = span->face_id;
  if (!count)
    return get_face(base);
  ids[count++] = base;
  return get_face(merged_face_id(ids, count));
}

static float mode_line_text_width(Font *font, const char *text, size_t length) {
  float width = 0.0f;
  for (size_t at = 0; at < length;) {
    size_t bytes = 0;
    uint32_t c = utf8_decode(text + at, length - at, &bytes);
    width += character_width(font, c);
    at += bytes ? bytes : 1;
  }
  return width;
}

static float mode_line_right_edge(Window *win) {
  float edge = win->x + win->width;
  Lisp area = lisp_lookup("mode-line-right-align-edge", NULL);
  if (lisp_is_symbol(area) && strcmp(lisp_symbol_name(area), "window") != 0)
    edge -= selected_frame->right_fringe_width;
  lisp_drop(&area);
  return edge;
}

/* Draw LINE run by run, noting where each span is for the mouse. */
static void draw_mode_line_text(Window *win, ModeLineText *line, int base,
                                float y, float height) {
  const float limit = win->x + win->width;
  float x = win->x;
  bool to_align = line->aligns_right;
  size_t span = 0;
  for (size_t at = 0; at < line->length;) {
    if (to_align && at >= line->align_right_at) {
      float width = 0.0f;
      for (size_t start = at, i = span; start < line->length;) {
        while (i < line->span_count && line->spans[i].end <= start)
          i++;
        ModeLineSpan *run = i < line->span_count ? &line->spans[i] : NULL;
        bool inside = run && run->start <= start;
        size_t end = inside ? run->end : run ? run->start : line->length;
        Font *font =
            get_face_font(mode_line_face(inside ? run : NULL, base, false));
        width += mode_line_text_width(font, line->text + start, end - start);
        start = end;
      }
      x = fmaxf(x, mode_line_right_edge(win) - width);
      to_align = false;
    }
    while (span < line->span_count && line->spans[span].end <= at)
      span++;
    ModeLineSpan *run = span < line->span_count ? &line->spans[span] : NULL;
    bool inside = run && run->start <= at;
    size_t end = inside ? run->end : run ? run->start : line->length;
    if (to_align && end > line->align_right_at)
      end = line->align_right_at;

    bool hovered = inside && selected_frame->mode_line_hover == win &&
                   at == run->start &&
                   selected_frame->mode_line_hover_start == run->start;
    Face *face = mode_line_face(inside ? run : NULL, base, hovered);
    Font *font = get_face_font(face);
    float width = mode_line_text_width(font, line->text + at, end - at);
    if (inside) {
      if (at == run->start)
        run->left = x;
      run->right = fminf(x + width, limit);
      if (memcmp(&face->bg, &get_face(base)->bg, sizeof(face->bg)) != 0)
        quad2D((vec2){x, y}, (vec2){run->right - x, height}, face->bg);
    }
    while (at < end && x < limit) {
      size_t bytes = 0;
      uint32_t c = utf8_decode(line->text + at, end - at, &bytes);
      float advance = character_width(font, c);
      if (x + advance > limit)
        break;
      character(font, c, x, y + font->descent * 2, face->fg);
      x += advance;
      at += bytes ? bytes : 1;
    }
    if (at < end) { // The edge was reached; the rest is not visible
      for (size_t i = span + 1; i < line->span_count; i++)
        line->spans[i].left = line->spans[i].right = 0.0f;
      return;
    }
  }
}

// NOTE We should use Scrissors to emulate emacs 100%
// Or do weird tricks with the order of drawing
// But we can’t because draw cakks are batched and reordered rn
// TODO it doesn't draw the right edge of the box
// when there is at least one vertical split
static void draw_modeline(Window *win) {
  TRACE_SCOPE(TRACE_MODE_LINE);
  if (!win)
    return;

  ModeLineText *mode_line;
  {
    TRACE_SCOPE(TRACE_MODELINE_FMT);
    mode_line = window_mode_line(win);
  }
  if (!mode_line->visible)
    return;

  // TODO Use cached selected_frame->line_height...
  Font *font = get_face_font(get_face(FACE_DEFAULT));
  float line_height = font->ascent + font->descent;
  float modeline_height = line_height;
  float modeline_y = win->y;

  // If minibuffer is active and this is the previous window, keep it
  // highlighted
  bool is_active =
      win->is_selected || (selected_frame->wm.minibuffer_active &&
                           win == selected_frame->wm.previous_window);

  Face *modeline_face = is_active ? face_cache->faces[FACE_MODE_LINE_ACTIVE]
                                  : face_cache->faces[FACE_MODE_LINE_INACTIVE];

  Color bg_color = modeline_face->bg;

  // Draw background over entire window width
  quad2D((vec2){win->x, modeline_y}, (vec2){win->width, modeline_height},
         bg_color);

  // Draw box if the face has one
  if (modeline_face->box) {
    Color box_color = modeline_face->box_color;
    float box_thickness = 1.0f; // You might want to make this configurable

    // Top edge
    quad2D((vec2){win->x, modeline_y}, (vec2){win->width, box_thickness},
           box_color);

    // Bottom edge
    quad2D((vec2){win->x, modeline_y + modeline_height - box_thickness},
           (vec2){win->width, box_thickness}, box_color);

    // Left edge
    quad2D((vec2){win->x, modeline_y}, (vec2){box_thickness, modeline_height},
           box_color);

    // Right edge
    quad2D((vec2){win->x + win->width - box_thickness, modeline_y},
           (vec2){box_thickness, modeline_height}, box_color);
  }

  draw_mode_line_text(win, mode_line,
                      is_active ? FACE_MODE_LINE_ACTIVE
                                : FACE_MODE_LINE_INACTIVE,
                      modeline_y, modeline_height);
}

static void draw_header_line(Window *win) {
  if (win->header_height <= 0.0f)
    return;
  ModeLineText *line = window_header_line(win);
  int id = face_id_from_name("header-line");
  Face *face = id >= 0 ? get_face(id) : NULL;
  if (!face)
    face = get_face(id = FACE_MODE_LINE_INACTIVE);
  float y = win->y + win->height;
  quad2D((vec2){win->x, y}, (vec2){win->width, win->header_height}, face->bg);
  float left = line->from_text ? window_text_left(win) : win->x;
  Window text = {.x = left, .width = win->x + win->width - left};
  draw_mode_line_text(&text, line, id, y, win->header_height);
}

static bool buffer_truncates_lines(Buffer *buffer) {
  static Lisp symbol = 0;
  return lisp_is_true(buffer_local_value(
      lisp_cached_symbol(&symbol, "truncate-lines"), buffer));
}

void wm_invalidate_scroll(void) { scroll_layout_generation++; }

/* Don't leave the rows above the accessible portion on the screen. */
static void keep_below_hidden_rows(Window *win, const Rows *rows) {
  float top = row_top(rows, rows_first(rows));
  if (win->scrolly < top)
    win->scrolly = top;
}

/* Scroll WIN so that the row of POSITION is its first. */
void wm_show_at_top(Window *win, size_t position) {
  Rows rows = rows_of_buffer(win->buffer, window_text_width(win));
  win->scrolly = row_top(&rows, row_at_position(&rows, position));
}

void update_window_scroll(Window *win) {
  TRACE_SCOPE(TRACE_SCROLL);
  if (win->is_minibuffer)
    return; // Don't scroll minibuffer

  Buffer *buffer = win->buffer;
  float usable_width = window_text_width(win);

  if (buffer->narrow_start) {
    Rows rows = rows_of_buffer(buffer, usable_width);
    keep_below_hidden_rows(win, &rows);
  }

  /* This is the overwhelmingly common typing case: the cached cursor is
   * still inside the viewport, so no font lookup, buffer-local lookup, or
   * rope traversal is necessary.  Layout changes bump the generation and
   * force the conservative path below. */
  if (win->scroll_cursor_valid && win->scroll_cursor_buffer == buffer &&
      win->scroll_cursor_point == win->point &&
      win->scroll_cursor_edit_serial == buffer->edit_serial &&
      win->scroll_cursor_layout_generation == scroll_layout_generation &&
      win->scroll_cursor_width == win->width &&
      win->scroll_cursor_height == win->height &&
      win->scroll_cursor_usable_width == usable_width) {
    float cursor_top = win->scroll_cursor_top;
    float cursor_bottom = cursor_top + win->scroll_cursor_line_height;
    bool vertically_visible =
        cursor_top >= win->scrolly &&
        cursor_bottom <= win->scrolly + win->scroll_cursor_usable_height;
    bool horizontally_visible =
        !win->scroll_cursor_truncate_lines ||
        (win->scroll_cursor_x >= win->scrollx &&
         win->scroll_cursor_x <= win->scrollx + usable_width);
    if (vertically_visible && horizontally_visible) {
      scroll_visibility_fast_hit_count++;
      return;
    }
  }

  Face *default_face = get_face(FACE_DEFAULT);
  Font *font = get_buffer_face_font(buffer, default_face);
  Font *modeline_font = get_face_font(default_face);
  float line_height = font->ascent + font->descent;

  bool truncate_lines = buffer_truncates_lines(buffer);

  // Account for a modeline only when this window actually displays one.
  float modeline_height = window_modeline_height(
      win,
      modeline_font ? modeline_font->ascent + modeline_font->descent : 0.0f);
  float usable_height = win->height - modeline_height;
  /* float usable_width = win->width - 2 * fringe_width; */
  float max_x = usable_width;

  bool cache_matches = win->scroll_cursor_valid &&
                       win->scroll_cursor_buffer == buffer &&
                       win->scroll_cursor_point == win->point &&
                       win->scroll_cursor_edit_serial == buffer->edit_serial &&
                       win->scroll_cursor_font == font &&
                       win->scroll_cursor_truncate_lines == truncate_lines &&
                       win->scroll_cursor_width == win->width &&
                       win->scroll_cursor_height == win->height &&
                       win->scroll_cursor_max_x == max_x;

  Rows rows = rows_of_lines(buffer, usable_width, truncate_lines);

  // Calculate cursor's line number and x position
  size_t cursor_line = 0;
  float cursor_x = 0;

  if (cache_matches) {
    cursor_line = win->scroll_cursor_line;
    cursor_x = win->scroll_cursor_x;
    scroll_cache_fast_hit_count++;
  } else {
    cursor_line = row_at_position(&rows, win->point);
    cursor_x = row_x_of(&rows, win->point);
  }

  // Vertical scrolling
  float cursor_top_y = row_top(&rows, cursor_line);
  float cursor_bottom_y = cursor_top_y + row_height(&rows, cursor_line);

  float window_top_buffer = win->scrolly + usable_height;
  float window_bottom_buffer = win->scrolly;

  /* Point keeps this distance from the edges. */
  float margin = (float)lisp_get_int("scroll-margin", 0) * line_height;
  float largest = floorf(usable_height / line_height / 4) * line_height;
  margin = win->is_minibuffer || margin < 0 ? 0
           : margin > largest               ? largest
                                            : margin;
  /* At the start of the text there is nothing to scroll to. */
  bool above = win->scrolly > 0 && cursor_top_y < window_bottom_buffer + margin;
  bool below = cursor_bottom_y > window_top_buffer - margin;
  if (above || below) {
    float wanted = above ? cursor_top_y - margin
                         : cursor_bottom_y + margin - usable_height;
    float lines = fabsf(wanted - win->scrolly) / line_height;
    int limit = lisp_get_int("scroll-conservatively", 0);
    int step = lisp_get_int("scroll-step", 0);
    if (limit > 100 || lines <= (float)(limit > step ? limit : step)) {
      /* Just enough, or by `scroll-step' if that is more. */
      if (limit <= 100 && step > 0 && lines < (float)step)
        wanted = win->scrolly + (float)(above ? -step : step) * line_height;
      size_t row = row_at_y(&rows, wanted);
      if (!above && row_top(&rows, row) < wanted - 0.01f * line_height)
        row++;
      win->scrolly = row_top(&rows, row);
    } else {
      win->scrolly =
          row_top(&rows, row_at_y(&rows, cursor_top_y - usable_height / 2.0f));
    }
    if (win->scrolly < 0)
      win->scrolly = 0;
  }

  // Horizontal scrolling (only when truncate-lines is true)
  if (truncate_lines) {
    float window_left = win->scrollx;
    float window_right = win->scrollx + usable_width;

    // Check if cursor is left of visible area
    if (cursor_x < window_left) {
      // Cursor is to the left - scroll to center it
      float half_window_width = usable_width / 2.0f;
      win->scrollx = cursor_x - half_window_width;

      // Don't scroll below 0
      if (win->scrollx < 0)
        win->scrollx = 0;
    }
    // Check if cursor is right of visible area
    else if (cursor_x > window_right) {
      // Cursor is to the right - scroll to center it
      float half_window_width = usable_width / 2.0f;
      win->scrollx = cursor_x - half_window_width;
    }
  } else {
    // When not truncating, reset horizontal scroll
    win->scrollx = 0;
  }

  if (buffer->narrow_start)
    keep_below_hidden_rows(win, &rows);

  win->scroll_cursor_valid = true;
  win->scroll_cursor_point = win->point;
  win->scroll_cursor_line = cursor_line;
  win->scroll_cursor_x = cursor_x;
  win->scroll_cursor_max_x = max_x;
  win->scroll_cursor_width = win->width;
  win->scroll_cursor_height = win->height;
  win->scroll_cursor_usable_width = usable_width;
  win->scroll_cursor_usable_height = usable_height;
  win->scroll_cursor_top = cursor_top_y;
  win->scroll_cursor_line_height = cursor_bottom_y - cursor_top_y;
  win->scroll_cursor_font = font;
  win->scroll_cursor_truncate_lines = truncate_lines;
  win->scroll_cursor_buffer = buffer;
  win->scroll_cursor_edit_serial = buffer->edit_serial;
  win->scroll_cursor_layout_generation = scroll_layout_generation;
}

void wm_note_point_change(Window *win, Buffer *buffer, size_t old_point,
                          size_t new_point) {
  if (!win || !buffer || !win->scroll_cursor_valid ||
      win->scroll_cursor_buffer != buffer ||
      win->scroll_cursor_point != old_point || new_point != old_point + 1 ||
      !rows_are_plain(buffer)) {
    if (win)
      win->scroll_cursor_valid = false;
    return;
  }

  /* A one-character forward move is safe both for ordinary motion and for
   * the common insert-at-point case (the edit serial advances by one).
   * Newlines are deliberately excluded because they change line topology. */
  uint32_t ch = rope_char_at(buffer->rope, old_point);
  bool same_text = buffer->edit_serial == win->scroll_cursor_edit_serial;
  bool one_char_insert =
      buffer->edit_serial == win->scroll_cursor_edit_serial + 1 &&
      buffer->last_edit_pos == old_point &&
      buffer->last_edit_insert_chars == 1 &&
      buffer->last_edit_delete_chars == 0;
  if (ch == '\n' || ch == '\t' || !win->scroll_cursor_font ||
      buffer->wrap_cache.words ||
      (!same_text && !one_char_insert)) {
    win->scroll_cursor_valid = false;
    return;
  }

  Font *font = (Font *)win->scroll_cursor_font;
  Character *info = font_get_character(font, ch);
  float width = info ? info->ax : 0.0f;
  bool wrap_index_matches =
      same_text && !win->scroll_cursor_truncate_lines &&
      buffer->wrap_cache.valid &&
      buffer->wrap_cache.cached_window_width == win->scroll_cursor_max_x &&
      buffer->wrap_cache.cached_font == font;
  if (wrap_index_matches) {
    /* Use the same indexed visual-row mapping as redisplay.  The local
     * width accumulator is only an approximation when font fallback or
     * shaping differs from the wrap cache, and a one-row error here makes
     * C-n scroll before the cursor reaches the modeline. */
    win->scroll_cursor_line = wrap_cache_visual_line_at(buffer, new_point);
  }
  if (!win->scroll_cursor_truncate_lines &&
      win->scroll_cursor_x + width > win->scroll_cursor_max_x) {
    win->scroll_cursor_x = width;
    if (!wrap_index_matches)
      win->scroll_cursor_line++;
  } else {
    win->scroll_cursor_x += width;
  }
  win->scroll_cursor_top =
      (float)win->scroll_cursor_line * win->scroll_cursor_line_height;
  win->scroll_cursor_point = new_point;
  win->scroll_cursor_edit_serial = buffer->edit_serial;
}

void update_windows_scroll() {
  fit_header_lines();
  fontify_visible_text();
  Window *leaves[MAX_LEAF_WINDOWS];
  int count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  // Update all leaf windows
  for (int i = 0; i < count; i++) {
    update_window_scroll(leaves[i]);
  }

  // TODO Also update minibuffer if active
  // get minibuffer scrolling right.
  /* if (selected_frame->wm.minibuffer_active && */
  /*     selected_frame->wm.minibuffer_window) { */
  /*     update_window_scroll(selected_frame->wm.minibuffer_window); */
  /* } */
}

static void draw_window(Window *win) {
  TRACE_SCOPE(TRACE_WINDOW_DRAW);
  if (!win)
    return;

  if (is_leaf_window(win)) {

    Face *default_face = get_face(FACE_DEFAULT);
    Font *font = win->buffer ? get_buffer_face_font(win->buffer, default_face)
                             : get_face_font(default_face);

    // Left fringe background
    quad2D((vec2){win->x, win->y},
           (vec2){selected_frame->left_fringe_width, win->height},
           face_cache->faces[FACE_FRINGE]->bg);

    // Right fringe background
    quad2D((vec2){win->x + win->width - selected_frame->right_fringe_width,
                  win->y},
           (vec2){selected_frame->right_fringe_width, win->height},
           face_cache->faces[FACE_FRINGE]->bg);

    if (win->buffer) {
      draw_buffer(win->buffer, win, window_text_left(win),
                  win->y + win->height - font->ascent + font->descent);
    }

    if (!win->is_minibuffer) {
      draw_modeline(win);
      draw_header_line(win);
    }

  } else {
    draw_window(win->left);
    draw_window(win->right);
  }
}

static void draw_dividers_recursive(Window *win) {
  if (!win || is_leaf_window(win))
    return;

  if (win->split_type == SPLIT_VERTICAL) {
    // Draw vertical divider between left and right
    float divider_x = win->x + win->width * win->split_ratio;
    float divider_width = 1.0f;

    quad2D((vec2){divider_x - divider_width / 2, win->y},
           (vec2){divider_width, win->height},
           face_cache->faces[FACE_WINDOW_DIVIDER]->bg);
  }

  // Recursively draw dividers in children
  draw_dividers_recursive(win->left);
  draw_dividers_recursive(win->right);
}

static void draw_window_dividers(const WindowManager *wm) {
  TRACE_SCOPE(TRACE_DIVIDERS);
  draw_dividers_recursive(wm->root);
}

/* What `window-min-height' leaves to the minibuffer. */
static float maximum_minibuffer_height(void) {
  size_t lines = lisp_get_size_t("window-min-height", 4);
  return (float)context.drawExtent.height -
         (float)lines * selected_frame->line_height;
}

int minibuffer_fitting_lines(void) {
  float height = maximum_minibuffer_height();
  if (context.drawExtent.height == 0 || selected_frame->line_height <= 0.0f)
    return INT_MAX; // There is no display
  int lines = (int)(height / selected_frame->line_height);
  return lines > 1 ? lines : 1;
}

/* What the height of the minibuffer follows from. */
typedef struct {
  Buffer *buffer;
  const rope_t *rope; // Vertico changes its rows without counting an edit
  size_t length;
  uint64_t edit_serial, properties, faces;
  Lisp remapping;
  Font *font;
  float width;
  bool truncated;
  size_t breaks;   // Newlines and wrapped lines
  float box_extra; // The borders of boxed text
} TextRows;

/* This is asked for in every frame, so the last answer is kept. */
static const TextRows *measure_minibuffer_text(Buffer *buffer, Font *plain,
                                               float width) {
  static TextRows last;
  static Lisp symbol;
  Lisp truncate = buffer_local_value(
      lisp_cached_symbol(&symbol, "truncate-lines"), buffer);
  size_t length = rope_char_length(buffer->rope);
  TextRows rows = {.buffer = buffer,
                   .rope = buffer->rope,
                   .length = length,
                   .edit_serial = buffer->edit_serial,
                   .properties = textprop_generation(buffer),
                   .faces = face_render_generation(),
                   .remapping = textprop_face_remapping_value(buffer),
                   .font = plain,
                   .width = width,
                   .truncated = lisp_is_true(truncate)};
  lisp_drop(&truncate);
  if (last.buffer == buffer && last.rope == rows.rope &&
      last.length == length && last.edit_serial == rows.edit_serial &&
      last.properties == rows.properties && last.faces == rows.faces &&
      last.remapping == rows.remapping && last.font == plain &&
      last.width == width && last.truncated == rows.truncated)
    return &last;

  size_t position = 0, run_end = 0;
  Font *font = plain;
  float plain_width = plain ? character_width(plain, ' ') : 0, x = 0;
  int scale = buffer_text_scale_amount(buffer);
  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, 0);
  for (uint32_t c; rope_iter_next_char(&iter, &c); position++) {
    if (position >= run_end) {
      size_t change = length;
      Face *face = get_face(
          get_face_id_and_next_change(buffer, position, length, &change));
      run_end = change > position ? change : position + 1;
      font = face ? get_face_font_at_scale(face, scale) : plain;
      if (face && face->box)
        rows.box_extra = 2.0f;
    }
    if (c == '\n') {
      rows.breaks++;
      x = 0;
      continue;
    }
    Character *glyph = font ? font_get_character(font, c) : NULL;
    float advance = glyph ? glyph->ax : plain_width;
    if (!rows.truncated && x + advance > width) {
      rows.breaks++;
      x = 0;
    }
    x += advance;
  }
  rope_iter_destroy(&iter);
  last = rows;
  return &last;
}

float calculate_minibuffer_height() {
  float *grown_height = &selected_frame->wm.minibuffer_grown_height;

  // Check resize-mini-windows setting
  // nil (#f) = don't resize
  // t (#t) = resize to fit text (can grow and shrink freely)
  // 'grow-only (default) = grow to fit, but never shrink (until closed/empty)
  Lisp resize_var = lisp_c_lookup("resize-mini-windows");
  bool grow_only = true; // Default is 'grow-only

  if (!lisp_is_false(resize_var)) {
    Lisp resize_val = lisp_variable_ref(resize_var);

    if (lisp_is_false(resize_val)) {
      // nil = don't resize at all
      return selected_frame->wm.minibuffer_window->height;
    } else if (lisp_is_true(resize_val) && lisp_is_bool(resize_val)) {
      // t = resize to fit text freely (can grow and shrink)
      grow_only = false;
    } else if (lisp_is_symbol(resize_val)) {
      // Check if it's 'grow-only
      static Lisp s_grow_only = 0;
      if (lisp_is_true(lisp_equal_p(
              resize_val, lisp_cached_symbol(&s_grow_only, "grow-only")))) {
        grow_only = true;
      }
    }
  }

  Buffer *buf = selected_frame->wm.minibuffer_window->buffer;
  Face *default_face = get_face(FACE_DEFAULT);
  Font *default_font = get_buffer_face_font(buf, default_face);
  float line_height = default_font
                          ? default_font->ascent + default_font->descent
                          : selected_frame->line_height;

  // Calculate usable width for text (excluding fringes)
  float usable_width =
      window_text_width(selected_frame->wm.minibuffer_window);

  size_t text_len = rope_char_length(buf->rope);

  if (text_len == 0) {
    *grown_height = 0.0f;
    return line_height; // Return to 1 line when empty
  }

  const TextRows *rows = measure_minibuffer_text(buf, default_font,
                                                 usable_width);
  // Candidate rows each end in a newline; nothing follows the last one.
  size_t row_count = rows->breaks + (minibuffer_shows_candidates() ? 0 : 1);
  float desired_height = line_height * (float)row_count + rows->box_extra * 2;

  // Get max-mini-window-height constraint
  Lisp max_var = lisp_c_lookup("max-mini-window-height");
  float max_height;

  if (!lisp_is_false(max_var)) {
    Lisp max_val = lisp_variable_ref(max_var);

    if (lisp_is_real(max_val)) {
      if (lisp_is_inexact(max_val)) {
        // Inexact number (float): fraction of frame height
        float fraction = (float)lisp_to_double(max_val);
        max_height = context.drawExtent.height * fraction;
      } else {
        // Exact number (integer): number of lines
        int max_lines = lisp_to_int(max_val);
        max_height = max_lines * line_height;
      }
    } else {
      // Invalid type, use default
      max_height = context.drawExtent.height * 0.25f;
    }
  } else {
    // Variable not found, use default (25% of frame)
    max_height = context.drawExtent.height * 0.25f;
  }

  // Apply max-mini-window-height constraint.  A candidate list limits itself.
  if (desired_height > max_height && !minibuffer_shows_candidates()) {
    desired_height = max_height;
  }

  float max_allowed_minibuffer_height = maximum_minibuffer_height();

  // Ensure minibuffer doesn't push windows above their minimum
  if (desired_height > max_allowed_minibuffer_height) {
    desired_height = max_allowed_minibuffer_height;
  }

  // Ensure we return at least one line height
  if (desired_height < line_height) {
    desired_height = line_height;
  }

  // `grow-only' never shrinks while the minibuffer stays in use; the echo area
  // always fits its message.
  if (grow_only && selected_frame->wm.minibuffer_active) {
    if (desired_height < *grown_height)
      desired_height = *grown_height;
    *grown_height = desired_height;
  }
  return desired_height;
}

// TODO When minibuffer window height changes we should onliy
// change the height of windows that touch the bottom of the frame
void wm_draw(WindowManager *wm) {
  TRACE_SCOPE(TRACE_WM_DRAW);
  // The minibuffer follows its contents; the other windows get what is left.
  float minibuffer_height = calculate_minibuffer_height();
  float root_y = wm->minibuffer_window->y + minibuffer_height;
  float root_height = context.drawExtent.height - root_y;
  if (minibuffer_height != wm->minibuffer_window->height ||
      root_y != wm->root->y || root_height != window_full_height(wm->root)) {
    wm->minibuffer_window->height = minibuffer_height;
    wm->root->y = root_y;
    set_window_height(wm->root, root_height);
    wm_recalculate_layout();
  }

  fit_header_lines();
  fontify_visible_text();
  draw_window(wm->root);
  draw_window_dividers(wm);
  draw_window(wm->minibuffer_window);
}

/// Window related editing functions

int recenter_positions = 0; // 0=middle, 1=top, 2=bottom

void recenter() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  Face *default_face = get_face(FACE_DEFAULT);
  Font *font = get_buffer_face_font(current_buffer, default_face);
  Font *modeline_font = get_face_font(default_face);
  float line_height = font->ascent + font->descent;
  float modeline_height = window_modeline_height(
      selected_frame->wm.selected,
      modeline_font ? modeline_font->ascent + modeline_font->descent : 0.0f);
  float usable_height = selected_frame->wm.selected->height - modeline_height;
  float visible_lines = usable_height / line_height;

  Rows rows = rows_of_buffer(current_buffer,
                             window_text_width(selected_frame->wm.selected));
  float cursor_y = row_top(
      &rows, row_at_position(&rows, selected_frame->wm.selected->point));
  float target_line;

  int arg = get_prefix_arg();

  // Handle different argument cases
  if (!prefix_arg_is_set() || prefix_arg().kind == PREFIX_REPEAT) {
    // No argument, or just C-u: center vertically
    target_line = visible_lines / 2.0f;
  } else if (arg >= 0) {
    // Positive ARG: put point on line ARG from top (0-indexed)
    target_line = (float)arg;
  } else {
    // Negative ARG: count from bottom
    // -1 means last visible line, -2 means second-to-last, etc.
    target_line = visible_lines + arg;
    // Don't let it go negative
    if (target_line < 0)
      target_line = 0;
  }

  // Set scroll so cursor appears on target_line
  // target_line is relative to the TOP of the visible window
  // So if we want cursor on target_line, we need:
  // scrolly = cursor_y - (target_line * line_height)
  selected_frame->wm.selected->scrolly = cursor_y - (target_line * line_height);

  // Ensure we don't scroll past the top of the buffer
  if (selected_frame->wm.selected->scrolly < 0)
    selected_frame->wm.selected->scrolly = 0;
}

void recenter_top_bottom() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  // If argument was manually set, just call recenter with that argument
  if (prefix_arg_is_set()) {
    recenter();
    return;
  }

  static Window *last_window = NULL;

  // Reset cycle if we're in a different window
  if (last_window != selected_frame->wm.selected) {
    recenter_positions = 0;
    last_window = selected_frame->wm.selected;
  }

  PrefixArg saved = prefix_arg();
  switch (recenter_positions) {
  case 0: // Middle
    clear_prefix_arg();
    break;
  case 1: // Top
    set_prefix_arg(0);
    break;
  case 2: // Bottom
    set_prefix_arg(-1);
    break;
  }
  recenter();
  recenter_positions = (recenter_positions + 1) % 3;
  prefix_arg_set(saved);
}

/* The character position LINES logical lines away from POSITION. */
static size_t position_lines_away(Buffer *buffer, size_t position,
                                  ptrdiff_t lines) {
  size_t line = line_index_at_pos(buffer, position);
  if (lines < 0 && line < (size_t)-lines)
    return 0;
  size_t target = line + (size_t)lines;
  return target >= buffer_line_count(buffer)
             ? rope_char_length(buffer->rope)
             : line_start_for_line(buffer, target);
}

/* Scroll the selected window LINES screen lines, down the buffer if positive.
 * Point stays unless it would leave the window.  As in Emacs, the last line
 * can come up to the top, and trying to go further only says so, or moves
 * point there first if `scroll-error-top-bottom' is set: by as many lines if
 * EXPLICIT, else all the way. */
static void scroll_window_lines(ptrdiff_t lines, bool explicit, Font *font,
                                float usable_height) {
  Window *window = selected_frame->wm.selected;
  Buffer *buffer = current_buffer;
  float line_height = font->ascent + font->descent;
  TRACE_SCOPE(TRACE_SCROLL_INDEX);
  Rows rows = rows_of_buffer(buffer, window_text_width(window));
  size_t point = window->point;
  size_t point_line = row_at_position(&rows, point);
  float topmost = row_top(&rows, rows_first(&rows));
  float furthest = row_top(&rows, rows_last(&rows));
  size_t first = row_at_y(&rows, window->scrolly);
  float part = window->scrolly - row_top(&rows, first); // Off the screen
  float scroll =
      lines < 0 && first < (size_t)-lines
          ? -1.0f
          : row_top(&rows, first + (size_t)lines) + part;

  if (lines > 0 ? scroll > furthest : window->scrolly <= topmost) {
    size_t end = lines > 0 ? buffer_end(buffer) : buffer_begin(buffer);
    if (point != end && lisp_get_bool("scroll-error-top-bottom", false))
      set_point(explicit ? position_lines_away(buffer, point, lines) : end);
    else
      message(lines > 0 ? "End of buffer" : "Beginning of buffer");
    return;
  }

  scroll = fmaxf(topmost, scroll);
  window->scrolly = scroll;
  float point_y = row_top(&rows, point_line) - scroll;
  size_t line;
  if (lines > 0 && point_y < 0.0f)
    line = row_at_y(&rows, scroll);
  else if (lines < 0 && point_y >= usable_height)
    line = row_at_y(&rows, scroll + usable_height - line_height);
  else
    return;
  set_point(row_start(&rows, line));
}

/* DIRECTION is 1 to go down the buffer and -1 to go up. */
static void scroll_command(int direction) {
  TRACE_SCOPE(TRACE_SCROLL_COMMAND);
  Window *window = selected_frame->wm.selected;
  if (is_minibuffer_window(window))
    return;
  Face *default_face = get_face(FACE_DEFAULT);
  Font *font = get_buffer_face_font(current_buffer, default_face);
  if (!font)
    return;
  Font *modeline_font = get_face_font(default_face);
  float usable_height =
      window->height -
      window_modeline_height(
          window, modeline_font ? modeline_font->ascent + modeline_font->descent
                                : 0.0f);

  /* The argument is a number of lines; none, or `-' alone, is a screenful. */
  PrefixArg argument = prefix_arg();
  ptrdiff_t lines = get_prefix_arg();
  bool screenful = argument.kind == PREFIX_NONE || argument.kind == PREFIX_MINUS;
  if (screenful) {
    ptrdiff_t screen =
        (ptrdiff_t)(usable_height / (font->ascent + font->descent)) -
        (ptrdiff_t)lisp_get_size_t("next-screen-context-lines", 2);
    lines *= screen > 1 ? screen : 1;
  }
  if (lines)
    scroll_window_lines(direction * lines, !screenful, font, usable_height);
}

void scroll_up_command() { scroll_command(1); }
void scroll_down_command() { scroll_command(-1); }

void scroll_other_window() {
  Window *original = selected_frame->wm.selected;
  Window *other = next_window(selected_frame->wm.selected);

  if (other == original || !other) {
    message("There is no other window");
    return;
  }

  // Temporarily switch to other window
  selected_frame->wm.selected = other;
  current_buffer = other->buffer;
  current_buffer->pt = other->point;
  scroll_up_command();

  // Switch back to original window
  selected_frame->wm.selected = original;
  current_buffer = original->buffer;
  current_buffer->pt = original->point;
}

void scroll_other_window_down() {
  Window *original = selected_frame->wm.selected;
  Window *other = next_window(selected_frame->wm.selected);

  if (other == original || !other) {
    message("There is no other window");
    return;
  }

  // Temporarily switch to other window
  selected_frame->wm.selected = other;
  current_buffer = other->buffer;
  current_buffer->pt = other->point;
  scroll_down_command();

  // Switch back to original window
  selected_frame->wm.selected = original;
  current_buffer = original->buffer;
  current_buffer->pt = original->point;
}

void move_to_window_line() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  Face *default_face = get_face(FACE_DEFAULT);
  Font *font = get_buffer_face_font(current_buffer, default_face);
  Font *modeline_font = get_face_font(default_face);
  float line_height = font->ascent + font->descent;
  float modeline_height = window_modeline_height(
      selected_frame->wm.selected,
      modeline_font ? modeline_font->ascent + modeline_font->descent : 0.0f);
  float usable_height = selected_frame->wm.selected->height - modeline_height;
  float visible_lines = usable_height / line_height;

  int arg = get_prefix_arg();

  float target_line_float;

  if (!prefix_arg_is_set()) {
    // No argument: center of window
    target_line_float = visible_lines / 2.0f;
  } else {
    if (arg < 0) {
      // Negative: count from bottom
      // -1 means last fully visible line
      target_line_float = visible_lines + arg;
      if (target_line_float < 0)
        target_line_float = 0;
    } else {
      // Positive or zero: count from top
      target_line_float = (float)arg;
    }
  }

  // Calculate the target Y position in buffer coordinates
  // This matches how recenter calculates: target_y = scrolly + (target_line *
  // line_height)
  float target_y = selected_frame->wm.selected->scrolly +
                   (target_line_float * line_height) + 1;
  Rows rows = rows_of_buffer(current_buffer,
                             window_text_width(selected_frame->wm.selected));
  size_t row = row_at_y(&rows, target_y);
  set_point(row > rows_last(&rows) ? buffer_end(current_buffer)
                                   : row_start(&rows, row));
}

void move_to_window_line_top_bottom() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  // If argument was manually set, just call move_to_window_line with that
  // argument
  if (prefix_arg_is_set()) {
    move_to_window_line();
    return;
  }

  static Window *last_window = NULL;

  // Reset cycle if we're in a different window
  if (last_window != selected_frame->wm.selected) {
    recenter_positions = 0;
    last_window = selected_frame->wm.selected;
  }

  PrefixArg saved = prefix_arg();
  switch (recenter_positions) {
  case 0: // Middle
    clear_prefix_arg();
    break;
  case 1: // Top
    set_prefix_arg(0);
    break;
  case 2: // Bottom
    set_prefix_arg(-1);
    break;
  }
  move_to_window_line();
  recenter_positions = (recenter_positions + 1) % 3;
  prefix_arg_set(saved);
}

// Find which window contains the given screen coordinates
static Window *find_window_at_point_recursive(Window *win, float x, float y) {
  if (!win)
    return NULL;

  // Check if point is within this window's bounds
  if (x >= win->x && x < win->x + win->width && y >= win->y &&
      y < win->y + win->height) {

    // If it's a leaf window, we found it
    if (is_leaf_window(win)) {
      return win;
    }

    // Otherwise, check children
    Window *result = find_window_at_point_recursive(win->left, x, y);
    if (result)
      return result;

    result = find_window_at_point_recursive(win->right, x, y);
    if (result)
      return result;
  }

  return NULL;
}

Window *window_at_pos(float x, float y) {
  // Check minibuffer first if active
  if (selected_frame->wm.minibuffer_active &&
      selected_frame->wm.minibuffer_window) {
    Window *mb = selected_frame->wm.minibuffer_window;
    if (x >= mb->x && x < mb->x + mb->width && y >= mb->y &&
        y < mb->y + mb->height) {
      return mb;
    }
  }

  // Then check regular windows
  return find_window_at_point_recursive(selected_frame->wm.root, x, y);
}

size_t point_at_window_pos(Window *win, float click_x, float click_y) {
  Buffer *buffer = win->buffer;
  bool truncate = buffer_truncates_lines(buffer);
  Rows rows = rows_of_lines(buffer, window_text_width(win), truncate);
  float y = win->y + win->height - click_y;
  float x = click_x - window_text_left(win);
  if (!win->is_minibuffer) {
    y += win->scrolly;
    if (truncate)
      x += win->scrollx;
  }
  size_t row = row_at_y(&rows, y), last = rows_last(&rows);
  if (row > last) // Below the text
    return buffer_end(buffer);
  size_t first = rows_first(&rows);
  return row_position_at(&rows, row > first ? row : first, x, false);
}

// TODO It shoul handle control characters like  being 2 columns visually.
void mouse_set_point(Window *window, int x, int y) {
  size_t new_point = point_at_window_pos(window, x, y);
  set_point(new_point);
  window->point = new_point;
  window->buffer->region.active = false;
  update_goal_column();
}

Window *get_buffer_window(Buffer *buffer) {
  if (!buffer || !selected_frame->wm.root)
    return NULL;

  Window *leaves[MAX_LEAF_WINDOWS];
  int count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  for (int i = 0; i < count; i++) {
    if (leaves[i]->buffer == buffer) {
      return leaves[i];
    }
  }

  // Also check minibuffer
  if (selected_frame->wm.minibuffer_window &&
      selected_frame->wm.minibuffer_window->buffer == buffer) {
    return selected_frame->wm.minibuffer_window;
  }

  return NULL;
}

/// Lisp

// Get minimum window width in pixels (columns + fringes)
Lisp lisp_window_min_pixel_width(Lisp window_obj) {
  (void)window_obj;
  // Get window-min-width in columns
  size_t min_cols = lisp_get_size_t("window-min-width", 9);

  // Get character width
  float char_width = frame_char_width(selected_frame);

  // Calculate minimum width: columns + fringes
  float min_width = (float)min_cols * char_width +
                    selected_frame->left_fringe_width +
                    selected_frame->right_fringe_width;

  return lisp_from_double(min_width);
}

// Get minimum window height in pixels (lines)
Lisp lisp_window_min_pixel_height(Lisp window_obj) {
  (void)window_obj;
  // Get window-min-height in lines
  size_t min_lines = lisp_get_size_t("window-min-height", 4);

  // Calculate minimum height: lines * line_height
  float min_height = (float)min_lines * selected_frame->line_height;

  return lisp_from_double(min_height);
}

static Lisp lisp_split_root_window_below(Lisp size) {
  int size_val = 0; // Default: 50/50 split

  if (!LISP_UNBOUND_P(size)) {
    if (!lisp_is_integer(size)) {
      lisp_wrong_type_arg("split-root-window-below", 1, size);
    }
    size_val = lisp_to_int(size); // negative is now valid: content-fit mode
  }

  Window *win = split_root_window_below(size_val);

  if (win) {
    return get_or_make_window_object(win);
  }

  return LISP_NIL;
}

void init_wm_bindings(void) {
  lisp_c_define_gsubr("split-root-window-below", 0, 1, 0,
                      lisp_split_root_window_below);
}
