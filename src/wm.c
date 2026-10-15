#include "wm.h"
#include "buffer.h"
#include "edit.h"
#include "faces.h"
#include "frame.h"
#include "lisp.h"
#include "minibuf.h"
#include "modeline.h"
#include "trace.h"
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
  win->split_type = SPLIT_NONE;
  win->split_ratio = DEFAULT_SPLIT_RATIO;
  win->is_selected = false;
  win->is_minibuffer = false;

  win->point = 0;
  return win;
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
  wm->root->height = height - minibuffer_height;
  wm->root->is_selected = true;

  wm->selected = wm->root;
  wm->window_count = 1;
  wm->minibuffer_active = false;
  wm->last_minibuffer_height = minibuffer_height;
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
  selected_frame->wm.root->height = selected_frame->height - minibuffer_height;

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

void recalculate_window_geometry(Window *win) {
  if (!win || is_leaf_window(win))
    return;

  if (win->split_type == SPLIT_VERTICAL) {
    float split_x = win->x + win->width * win->split_ratio;

    if (win->left) {
      win->left->x = win->x;
      win->left->y = win->y;
      win->left->width = win->width * win->split_ratio;
      win->left->height = win->height;
      recalculate_window_geometry(win->left);
    }

    if (win->right) {
      win->right->x = split_x;
      win->right->y = win->y;
      win->right->width = win->width * (1.0f - win->split_ratio);
      win->right->height = win->height;
      recalculate_window_geometry(win->right);
    }
  } else if (win->split_type == SPLIT_HORIZONTAL) {
    float split_y = win->y + win->height * win->split_ratio;

    if (win->left) { // Top window
      win->left->x = win->x;
      win->left->y = split_y;
      win->left->width = win->width;
      win->left->height = win->height * (1.0f - win->split_ratio);
      recalculate_window_geometry(win->left);
    }

    if (win->right) { // Bottom window
      win->right->x = win->x;
      win->right->y = win->y;
      win->right->width = win->width;
      win->right->height = win->height * win->split_ratio;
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

// TODO Implement split_root_window_right
Window *split_root_window_below(int size) {
  Window *root = selected_frame->wm.root;
  Window *original_selected = selected_frame->wm.selected;

  Window *top_wrapper = window_create(NULL, root->buffer);
  Window *bottom_window = window_create(NULL, current_buffer);

  if (!top_wrapper || !bottom_window) {
    if (top_wrapper)
      window_destroy(top_wrapper);
    if (bottom_window)
      window_destroy(bottom_window);
    return NULL;
  }

  top_wrapper->split_type = root->split_type;
  top_wrapper->left = root->left;
  top_wrapper->right = root->right;
  top_wrapper->buffer = root->buffer;
  top_wrapper->point = root->point;
  top_wrapper->scrollx = root->scrollx;
  top_wrapper->scrolly = root->scrolly;
  top_wrapper->is_selected = false;

  if (root->left)
    root->left->parent = top_wrapper;
  if (root->right)
    root->right->parent = top_wrapper;

  // Calculate split ratio
  // In SPLIT_HORIZONTAL: left=top gets (1-ratio), right=bottom gets ratio
  // A positive size is a line count; a negative size is a line count in
  // "content-fit" mode. Either way the bottom pane gets |size| text lines
  // plus one extra line so the modeline/last line isn't clipped.
  float split_ratio;
  float total_height = root->height;

  if (size == 0) {
    split_ratio = DEFAULT_SPLIT_RATIO; // 50/50
  } else {
    float bottom_height =
        (fabsf((float)size) + 1.0f) * selected_frame->line_height;
    split_ratio = part_ratio(bottom_height, total_height);
  }

  root->split_type = SPLIT_HORIZONTAL;
  root->left = top_wrapper;
  root->right = bottom_window;
  root->split_ratio = split_ratio;

  top_wrapper->parent = root;
  bottom_window->parent = root;

  selected_frame->wm.window_count++;
  wm_recalculate_layout();

  selected_frame->wm.selected = original_selected;
  current_buffer = original_selected->buffer;
  current_buffer->pt = original_selected->point;

  return bottom_window;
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
      selected_frame->line_height;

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
  target_window->buffer = buffer;
  target_window->point = 0;

  // Keep original selection
  current_buffer = original_selected->buffer;
  current_buffer->pt = original_selected->point;

  return target_window;
}

void delete_window() {
  if (!selected_frame->wm.selected->parent ||
      selected_frame->wm.window_count <= 1 ||
      is_minibuffer_window(selected_frame->wm.selected)) {
    message("Attempt to delete minibuffer or sole ordinary window");
    return;
  }

  Window *parent = selected_frame->wm.selected->parent;
  Window *sibling = (parent->left == selected_frame->wm.selected)
                        ? parent->right
                        : parent->left;

  if (!sibling)
    return;

  Window *new_selected = is_leaf_window(sibling) ? sibling : NULL;
  if (!new_selected) {
    Window *leaves[MAX_LEAF_WINDOWS];
    int count = collect_leaf_windows(sibling, leaves, MAX_LEAF_WINDOWS);
    if (count > 0)
      new_selected = leaves[0];
  }

  Window *deleted = selected_frame->wm.selected;
  deleted->parent = NULL;
  window_destroy(deleted);

  sibling->parent = parent->parent;

  if (parent->parent) {
    if (parent->parent->left == parent) {
      parent->parent->left = sibling;
    } else {
      parent->parent->right = sibling;
    }
  } else {
    selected_frame->wm.root = sibling;
  }

  sibling->x = parent->x;
  sibling->y = parent->y;
  sibling->width = parent->width;
  sibling->height = parent->height;

  parent->left = NULL;
  parent->right = NULL;
  window_destroy(parent);

  if (new_selected) {
    new_selected->is_selected = true;
    selected_frame->wm.selected = new_selected;
    set_buffer(new_selected->buffer);
    current_buffer->pt = new_selected->point;
  }

  selected_frame->wm.window_count--;
  wm_recalculate_layout();
}

void delete_other_windows() {
  if (is_minibuffer_window(selected_frame->wm.selected)) {
    message("Can’t expand minibuffer to full frame");
    return;
  }
  if (selected_frame->wm.window_count <= 1) {
    message("No other windows to delete");
    return;
  }

  float x = selected_frame->wm.root->x;
  float y = selected_frame->wm.root->y;
  float width = selected_frame->wm.root->width;
  float height = selected_frame->wm.root->height;

  window_destroy(selected_frame->wm.root);

  selected_frame->wm.root = window_create(NULL, current_buffer);
  selected_frame->wm.root->x = x;
  selected_frame->wm.root->y = y;
  selected_frame->wm.root->width = width;
  selected_frame->wm.root->height = height;
  selected_frame->wm.root->is_selected = true;

  selected_frame->wm.selected = selected_frame->wm.root;
  selected_frame->wm.window_count = 1;
  current_buffer = current_buffer;
}

static void balance_recursive(Window *win) {
  if (!win || is_leaf_window(win))
    return;
  win->split_ratio = 0.5f;
  balance_recursive(win->left);
  balance_recursive(win->right);
}

void balance_windows() {
  balance_recursive(selected_frame->wm.root);
  wm_recalculate_layout();
}

// TODO Doesn’t behave like emacs and we should support ARG
void enlarge_window() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;
  if (!selected_frame->wm.selected->parent)
    return;

  Window *parent = selected_frame->wm.selected->parent;
  float delta = 0.1f;

  if (parent->left == selected_frame->wm.selected) {
    parent->split_ratio = clamp_split_ratio(parent->split_ratio + delta);
  } else {
    parent->split_ratio = clamp_split_ratio(parent->split_ratio - delta);
  }

  wm_recalculate_layout();
}

// TODO Doesn’t behave like emacs and we should support ARG
void shrink_window() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;
  if (!selected_frame->wm.selected || !selected_frame->wm.selected->parent)
    return;

  Window *parent = selected_frame->wm.selected->parent;
  float delta = 0.1f;

  if (parent->left == selected_frame->wm.selected) {
    parent->split_ratio = clamp_split_ratio(parent->split_ratio - delta);
  } else {
    parent->split_ratio = clamp_split_ratio(parent->split_ratio + delta);
  }

  wm_recalculate_layout();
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

  ModeLineText mode_line;
  {
    TRACE_SCOPE(TRACE_MODELINE_FMT);
    mode_line = format_mode_line(win);
  }
  if (!mode_line.visible) {
    free_mode_line_text(&mode_line);
    return;
  }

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

  // Draw mode-line text with clipping
  float text_x = win->x; // Start at window edge, not after fringe
  float text_y = modeline_y + font->descent * 2;

  // Calculate max X position (end of window)
  float max_x = win->x + win->width;

  // Draw character by character, stopping at window boundary
  float x = text_x;
  char *ptr = mode_line.text;
  size_t text_index = 0;
  size_t span_index = 0;

  while (*ptr && x < max_x) {
    unsigned char c = *ptr;

    // Skip non-ASCII for simplicity
    if (c >= 128) {
      ptr++;
      text_index++;
      continue;
    }

    while (span_index < mode_line.span_count &&
           text_index >= mode_line.spans[span_index].end)
      span_index++;

    Face *text_face = modeline_face;
    if (span_index < mode_line.span_count &&
        text_index >= mode_line.spans[span_index].start &&
        text_index < mode_line.spans[span_index].end) {
      Face *span_face = get_face(mode_line.spans[span_index].face_id);
      if (span_face)
        text_face = span_face;
    }
    Font *text_font = get_face_font(text_face);
    if (!text_font)
      text_font = font;
    float char_width = character_width(text_font, c);

    // Check if this character would go past the boundary
    if (x + char_width > max_x) {
      break;
    }

    character(text_font, c, x, text_y, text_face->fg);
    x += char_width;
    ptr++;
    text_index++;
  }

  free_mode_line_text(&mode_line);
}

void update_window_scroll(Window *win) {
  TRACE_SCOPE(TRACE_SCROLL);
  if (win->is_minibuffer)
    return; // Don't scroll minibuffer

  Buffer *buffer = win->buffer;
  float usable_width = win->width - (selected_frame->left_fringe_width +
                                     selected_frame->right_fringe_width);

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
    float cursor_top = win->scroll_cursor_line * win->scroll_cursor_line_height;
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

  // Get truncate-lines buffer-local variable
  static Lisp s_truncate_lines = 0;
  Lisp truncate_lines_val = buffer_local_value(
      lisp_cached_symbol(&s_truncate_lines, "truncate-lines"), buffer);
  bool truncate_lines = lisp_is_true(truncate_lines_val);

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

  // Calculate cursor's line number and x position
  size_t cursor_line = 0;
  float cursor_x = 0;

  if (cache_matches) {
    cursor_line = win->scroll_cursor_line;
    cursor_x = win->scroll_cursor_x;
    scroll_cache_fast_hit_count++;
  } else {
    if (truncate_lines) {
      cursor_line = (size_t)line_number_at_pos(buffer, win->point) - 1;
    } else {
      wrap_cache_ensure(buffer, max_x, max_x);
      cursor_line = wrap_cache_visual_line_at(buffer, win->point);
    }

    size_t line_start = line_at_char(buffer, win->point);
    float x = 0;
    rope_iter_t iter;
    rope_iter_init(&iter, buffer->rope, line_start);
    uint32_t ch;
    size_t i = line_start;
    while (i < win->point && rope_iter_next_char(&iter, &ch)) {
      Character *char_info = font_get_character(font, ch);
      float cw = char_info ? char_info->ax : 0;
      if (!truncate_lines && x + cw > max_x)
        x = 0;
      x += cw;
      i++;
    }
    rope_iter_destroy(&iter);
    cursor_x = x;
  }

  // Vertical scrolling
  float cursor_top_y = cursor_line * line_height;
  float cursor_bottom_y = cursor_top_y + line_height;

  float window_top_buffer = win->scrolly + usable_height;
  float window_bottom_buffer = win->scrolly;

  // Check if cursor is above visible area (needs scroll up)
  if (cursor_top_y < window_bottom_buffer) {
    // Cursor is above the window - center it
    float visible_lines = usable_height / line_height;
    float half_window_lines = visible_lines / 2.0f;
    win->scrolly = cursor_top_y - (half_window_lines * line_height);

    // Don't scroll below 0
    if (win->scrolly < 0)
      win->scrolly = 0;

    // Snap to line boundary for clean alignment
    win->scrolly = floorf(win->scrolly / line_height) * line_height;
  }
  // Check if cursor is below visible area (needs scroll down)
  else if (cursor_bottom_y > window_top_buffer) {
    // Cursor is below the window - center it
    float visible_lines = usable_height / line_height;
    float half_window_lines = visible_lines / 2.0f;
    win->scrolly = cursor_top_y - (half_window_lines * line_height);

    // Snap to line boundary for clean alignment
    win->scrolly = floorf(win->scrolly / line_height) * line_height;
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

  win->scroll_cursor_valid = true;
  win->scroll_cursor_point = win->point;
  win->scroll_cursor_line = cursor_line;
  win->scroll_cursor_x = cursor_x;
  win->scroll_cursor_max_x = max_x;
  win->scroll_cursor_width = win->width;
  win->scroll_cursor_height = win->height;
  win->scroll_cursor_usable_width = usable_width;
  win->scroll_cursor_usable_height = usable_height;
  win->scroll_cursor_line_height = line_height;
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
      win->scroll_cursor_point != old_point || new_point != old_point + 1) {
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
  if (ch == '\n' || !win->scroll_cursor_font ||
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
  win->scroll_cursor_point = new_point;
  win->scroll_cursor_edit_serial = buffer->edit_serial;
}

void update_windows_scroll() {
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
      draw_buffer(win->buffer, win, win->x + selected_frame->left_fringe_width,
                  win->y + win->height - font->ascent + font->descent);
    }

    if (!win->is_minibuffer)
      draw_modeline(win);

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

float calculate_minibuffer_height() {
  // Static variable to track max height reached during this minibuffer session
  static float max_height_reached = 0.0f;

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
      selected_frame->wm.minibuffer_window->width -
      (selected_frame->left_fringe_width + selected_frame->right_fringe_width);

  size_t text_len = rope_char_length(buf->rope);

  // Reset max_height_reached when buffer becomes empty
  if (text_len == 0) {
    max_height_reached = 0.0f;
    return line_height; // Return to 1 line when empty
  }

  size_t visual_line_count = 1; // At least one line
  float x = 0;

  size_t buf_len = rope_char_length(buf->rope);
  float box_extra = 0.0f; // extra pixels from box borders (top + bottom)
  Character *space =
      default_font ? font_get_character(default_font, ' ') : NULL;
  float default_char_width = space ? space->ax : selected_frame->column_width;
  size_t char_pos = 0;

  // The face is constant over [char_pos, face_end), so only re-query it when
  // leaving that range instead of once per character.
  size_t face_end = 0;
  Face *face = NULL;

  rope_iter_t iter;
  rope_iter_init(&iter, buf->rope, 0);

  uint32_t ch;
  while (rope_iter_next_char(&iter, &ch)) {
    if (char_pos >= face_end) {
      size_t next_change = buf_len;
      int fid =
          get_face_id_and_next_change(buf, char_pos, buf_len, &next_change);
      face_end = next_change > char_pos ? next_change : char_pos + 1;
      face = get_face(fid);
      if (face && face->box) {
        float thickness = 1.0f; // box_line_thickness
        float candidate = thickness * 2.0f;
        if (candidate > box_extra)
          box_extra = candidate;
      }
    }

    if (ch == '\n') {
      visual_line_count++;
      x = 0;
    } else {
      float char_width = default_char_width;
      if (face) {
        Font *font = get_buffer_face_font(buf, face);
        if (font) {
          Character *ci = font_get_character(font, ch);
          if (ci)
            char_width = ci->ax;
        }
      }
      if (x + char_width > usable_width) {
        visual_line_count++;
        x = 0;
      }
      x += char_width;
    }
    char_pos++;
  }

  rope_iter_destroy(&iter);

  // Calculate desired height based on content, adding box border space if
  // needed
  float desired_height = line_height * visual_line_count + box_extra * 2;

  // TODO calculate actual height of lines
  /* float desired_height = 0; */
  /* size_t line_start = 0; */
  /* size_t line_end_pos = 0; */
  /* // measure each visual line's actual max font height */
  /* // we need to re-walk; simplest: measure logical lines (visual wrap is rare
   * in minibuffer) */
  /* { */
  /*     size_t pos = 0; */
  /*     size_t blen = rope_char_length(buf->rope); */
  /*     while (pos <= blen) { */
  /*         size_t lend = next_line_at_char(buf, pos); */
  /*         float lh = measure_line_max_font_height(buf, pos, lend,
   * selected_frame->line_height); */
  /*         desired_height += lh; */
  /*         if (lend >= blen) break; */
  /*         pos = lend; */
  /*     } */
  /* } */
  /* desired_height += box_extra * 2; */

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

  // Apply max-mini-window-height constraint
  if (desired_height > max_height) {
    desired_height = max_height;
  }

  // Calculate minimum height for windows above minibuffer
  size_t min_lines = lisp_get_size_t("window-min-height", 4);
  float min_window_height = (float)min_lines * selected_frame->line_height;

  // Calculate maximum allowed minibuffer height without violating
  // window-min-height
  float frame_height = context.drawExtent.height;
  float max_allowed_minibuffer_height = frame_height - min_window_height;

  // Ensure minibuffer doesn't push windows above their minimum
  if (desired_height > max_allowed_minibuffer_height) {
    desired_height = max_allowed_minibuffer_height;
  }

  // Ensure we return at least one line height
  if (desired_height < line_height) {
    desired_height = line_height;
  }

  // Apply 'grow-only behavior: never shrink below max reached
  if (grow_only) {
    if (desired_height > max_height_reached) {
      max_height_reached = desired_height;
    }
    return max_height_reached;
  }

  return desired_height;
}

// TODO When minibuffer window height changes we should onliy
// change the height of windows that touch the bottom of the frame
void wm_draw(WindowManager *wm) {
  TRACE_SCOPE(TRACE_WM_DRAW);
  // Calculate minibuffer height dynamically each frame
  float minibuffer_height = calculate_minibuffer_height();

  // Check if minibuffer height changed. This belongs to the window manager,
  // not a process-global static: every frame has an independent minibuffer.
  if (!(wm->last_minibuffer_height >= 0.0f)) {
    wm->last_minibuffer_height = wm->minibuffer_window->height;
  }

  bool minibuffer_height_changed =
      (minibuffer_height != wm->last_minibuffer_height);

  // Only adjust layout if height actually changed
  if (minibuffer_height_changed) {
    wm->last_minibuffer_height = minibuffer_height;

    wm->minibuffer_window->height = minibuffer_height;

    float frame_height = context.drawExtent.height;
    wm->root->y = wm->minibuffer_window->y + minibuffer_height;
    wm->root->height = frame_height - wm->root->y;

    if (!is_leaf_window(wm->root)) {
      wm_recalculate_layout();
    }
  }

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

  // Calculate cursor's line number
  size_t cursor_line = 0;
  rope_iter_t iter;
  rope_iter_init(&iter, current_buffer->rope, 0);

  uint32_t ch;
  size_t i = 0;
  float x = 0;
  float max_x =
      selected_frame->wm.selected->width -
      (selected_frame->left_fringe_width + selected_frame->right_fringe_width);

  while (i < selected_frame->wm.selected->point &&
         rope_iter_next_char(&iter, &ch)) {
    if (ch == '\n') {
      cursor_line++;
      x = 0;
    } else {
      float char_width = character_width(font, ch);
      if (x + char_width > max_x) {
        cursor_line++;
        x = 0;
      }

      Character *char_info = font_get_character(font, ch);
      if (char_info) {
        x += char_info->ax;
      }
    }
    i++;
  }

  rope_iter_destroy(&iter);

  float cursor_y = cursor_line * line_height;
  float target_line;

  int arg = get_prefix_arg();
  bool raw_prefix_arg = get_raw_prefix_arg();

  // Handle different argument cases
  if (!raw_prefix_arg && !argument_manually_set) {
    // No argument: center vertically
    target_line = visible_lines / 2.0f;
  } else if (raw_prefix_arg) {
    // C-u prefix: center vertically (same as no argument)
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
  if (argument_manually_set) {
    recenter();
    return;
  }

  static Window *last_window = NULL;

  // Reset cycle if we're in a different window
  if (last_window != selected_frame->wm.selected) {
    recenter_positions = 0;
    last_window = selected_frame->wm.selected;
  }

  // Save current arg state
  int arg = get_prefix_arg();
  bool raw_prefix_arg = get_raw_prefix_arg();
  bool saved_prefix_set = prefix_arg_is_set();
  int saved_arg = arg;
  bool saved_raw_prefix = raw_prefix_arg;
  bool saved_manually_set = argument_manually_set;

  // Set appropriate arg for recenter based on cycle state
  argument_manually_set = true;

  switch (recenter_positions) {
  case 0:                  // Middle
    raw_prefix_arg = true; // Use C-u behavior (center)
    set_raw_prefix_arg(true);
    argument_manually_set = false;
    recenter();
    recenter_positions = 1;
    break;

  case 1: // Top (line 0)
    raw_prefix_arg = false;
    set_raw_prefix_arg(false);
    arg = 0;
    set_prefix_arg(0);
    recenter();
    recenter_positions = 2;
    break;

  case 2: // Bottom (last visible line)
    raw_prefix_arg = false;
    set_raw_prefix_arg(false);
    arg = -1;
    set_prefix_arg(-1);
    recenter();
    recenter_positions = 0; // Cycle back to middle
    break;
  }

  // Restore arg state
  arg = saved_arg;
  if (saved_prefix_set)
    set_prefix_arg(arg);
  else
    clear_prefix_arg();
  raw_prefix_arg = saved_raw_prefix;
  set_raw_prefix_arg(raw_prefix_arg);
  argument_manually_set = saved_manually_set;
}

static size_t scroll_cursor_visual_line(Buffer *buffer, size_t point,
                                        Font *font, float max_x) {
  TRACE_SCOPE(TRACE_SCROLL_CURSOR_SCAN);
  size_t visual_line = 0;
  float x = 0.0f;
  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, 0);
  uint32_t ch;
  size_t i = 0;
  while (i < point && rope_iter_next_char(&iter, &ch)) {
    if (ch == '\n') {
      visual_line++;
      x = 0.0f;
    } else {
      float char_width = character_width(font, ch);
      if (x + char_width > max_x) {
        visual_line++;
        x = 0.0f;
      }
      Character *char_info = font_get_character(font, ch);
      if (char_info)
        x += char_info->ax;
    }
    i++;
  }
  rope_iter_destroy(&iter);
  return visual_line;
}

static size_t scroll_total_visual_lines(Buffer *buffer, Font *font,
                                        float max_x) {
  TRACE_SCOPE(TRACE_SCROLL_TOTAL_SCAN);
  size_t total_lines = 0;
  float x = 0.0f;
  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, 0);
  uint32_t ch;
  while (rope_iter_next_char(&iter, &ch)) {
    if (ch == '\n') {
      total_lines++;
      x = 0.0f;
    } else {
      float char_width = character_width(font, ch);
      if (x + char_width > max_x) {
        total_lines++;
        x = 0.0f;
      }
      Character *char_info = font_get_character(font, ch);
      if (char_info)
        x += char_info->ax;
    }
  }
  rope_iter_destroy(&iter);
  return total_lines;
}

static bool scroll_cached_visual_metrics(Buffer *buffer, Font *font,
                                         float max_x, size_t point,
                                         size_t *cursor_line,
                                         size_t *total_lines) {
  TRACE_SCOPE(TRACE_SCROLL_INDEX);
  wrap_cache_ensure(buffer, max_x, max_x);
  WrapCache *cache = &buffer->wrap_cache;
  if (!cache->valid || cache->cached_window_width != max_x ||
      cache->cached_font != font)
    return false;

  if (cursor_line)
    *cursor_line = wrap_cache_visual_line_at(buffer, point);
  if (total_lines)
    *total_lines = buffer_line_count(buffer) - 1 + cache->count;
  return true;
}

/* int next_screen_context_lines = 2;  // Lines of overlap when scrolling full
 * screen */

void scroll_up_command() {
  TRACE_SCOPE(TRACE_SCROLL_COMMAND);
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  Face *default_face = get_face(FACE_DEFAULT);
  Font *font;
  {
    TRACE_SCOPE(TRACE_SCROLL_FONT);
    font = get_buffer_face_font(current_buffer, default_face);
  }
  Font *modeline_font = get_face_font(default_face);
  float line_height = font->ascent + font->descent;
  float modeline_height;
  {
    TRACE_SCOPE(TRACE_SCROLL_MODELINE);
    modeline_height = window_modeline_height(
        selected_frame->wm.selected,
        modeline_font ? modeline_font->ascent + modeline_font->descent : 0.0f);
  }
  float usable_height = selected_frame->wm.selected->height - modeline_height;
  float visible_lines = usable_height / line_height;

  int arg = get_prefix_arg();
  bool raw_prefix_arg = get_raw_prefix_arg();
  bool manually_set = argument_manually_set;

  int lines_to_scroll;

  if (!manually_set && !raw_prefix_arg) {
    // No argument: scroll nearly full screen (leave context lines)
    {
      TRACE_SCOPE(TRACE_SCROLL_CONFIG);
      lines_to_scroll = (int)(visible_lines -
                              lisp_get_size_t("next-screen-context-lines", 2));
    }
    if (lines_to_scroll < 1)
      lines_to_scroll = 1;
  } else if (raw_prefix_arg && arg < 0) {
    // C-u - prefix: scroll down by nearly full screen
    scroll_down_command();
    return;
  } else if (arg < 0) {
    // Negative ARG: scroll down
    set_prefix_arg(-arg);
    scroll_down_command();
    set_prefix_arg(arg); // Restore
    return;
  } else {
    // Explicit positive ARG: scroll that many lines
    lines_to_scroll = arg;
  }

  float max_x =
      selected_frame->wm.selected->width -
      (selected_frame->left_fringe_width + selected_frame->right_fringe_width);
  size_t cursor_line = 0;
  size_t total_lines = 0;
  if (!scroll_cached_visual_metrics(current_buffer, font, max_x,
                                    selected_frame->wm.selected->point,
                                    &cursor_line, &total_lines)) {
    cursor_line = scroll_cursor_visual_line(
        current_buffer, selected_frame->wm.selected->point, font, max_x);
    total_lines = scroll_total_visual_lines(current_buffer, font, max_x);
  }
  rope_iter_t iter;
  uint32_t ch;
  float x = 0.0f;

  float cursor_y = cursor_line * line_height;
  float max_scroll = total_lines * line_height - usable_height;
  if (max_scroll < 0)
    max_scroll = 0;

  // Try to scroll
  float new_scroll =
      selected_frame->wm.selected->scrolly + (lines_to_scroll * line_height);

  // A negative argument must not produce a negative scroll offset; the
  // upward path already clamps at 0, so mirror that here.
  if (new_scroll < 0.0f)
    new_scroll = 0.0f;

  // Check if we can scroll
  if (new_scroll > max_scroll) {
    // Can't scroll further
    // Check if we're already at end of buffer
    if (selected_frame->wm.selected->point >=
        rope_char_length(current_buffer->rope)) {
      message("End of buffer");
      return;
    }

    // Move point instead
    if (manually_set) {
      // Move by ARG lines
      size_t new_point = selected_frame->wm.selected->point;
      rope_iter_t move_iter;
      rope_iter_init(&move_iter, current_buffer->rope, new_point);

      int lines_moved = 0;
      while (lines_moved < lines_to_scroll &&
             rope_iter_next_char(&move_iter, &ch)) {
        if (ch == '\n') {
          lines_moved++;
          if (lines_moved == lines_to_scroll) {
            new_point = move_iter.char_pos;
            break;
          }
        }
        new_point = move_iter.char_pos;
      }
      rope_iter_destroy(&move_iter);

      set_point(new_point);
    } else {
      // Move to end of buffer
      set_point(rope_char_length(current_buffer->rope));
    }

    // Clamp scroll to max
    selected_frame->wm.selected->scrolly = max_scroll;
  } else {
    // Can scroll normally
    selected_frame->wm.selected->scrolly = new_scroll;

    // Check if cursor is now off-screen (above the visible area)
    float cursor_relative_y = cursor_y - selected_frame->wm.selected->scrolly;

    if (cursor_relative_y < 0) {
      // Cursor scrolled off top, move it to top of window
      size_t top_line =
          (size_t)(selected_frame->wm.selected->scrolly / line_height);

      // Find character position for that line
      size_t pos;
      if (scroll_cached_visual_metrics(current_buffer, font, max_x,
                                       selected_frame->wm.selected->point, NULL,
                                       NULL)) {
        pos = wrap_cache_line_start_at(current_buffer, top_line);
      } else {
        rope_iter_init(&iter, current_buffer->rope, 0);
        size_t current_line = 0;
        pos = 0;
        x = 0;

        while (rope_iter_next_char(&iter, &ch)) {
          if (current_line == top_line) {
            break;
          }

          if (ch == '\n') {
            current_line++;
            x = 0;
          } else {
            float char_width = character_width(font, ch);
            if (x + char_width > max_x) {
              current_line++;
              x = 0;
            }

            Character *char_info = font_get_character(font, ch);
            if (char_info) {
              x += char_info->ax;
            }
          }
          pos = iter.char_pos;
        }
        rope_iter_destroy(&iter);
      }

      set_point(pos);
    }
  }
}

void scroll_down_command() {
  TRACE_SCOPE(TRACE_SCROLL_COMMAND);
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  Face *default_face = get_face(FACE_DEFAULT);
  Font *font;
  {
    TRACE_SCOPE(TRACE_SCROLL_FONT);
    font = get_buffer_face_font(current_buffer, default_face);
  }
  Font *modeline_font = get_face_font(default_face);
  float line_height = font->ascent + font->descent;
  float modeline_height;
  {
    TRACE_SCOPE(TRACE_SCROLL_MODELINE);
    modeline_height = window_modeline_height(
        selected_frame->wm.selected,
        modeline_font ? modeline_font->ascent + modeline_font->descent : 0.0f);
  }
  float usable_height = selected_frame->wm.selected->height - modeline_height;
  float visible_lines = usable_height / line_height;

  int arg = get_prefix_arg();
  bool raw_prefix_arg = get_raw_prefix_arg();
  bool manually_set = argument_manually_set;

  int lines_to_scroll;

  if (!manually_set && !raw_prefix_arg) {
    // No argument: scroll nearly full screen (leave context lines)
    {
      TRACE_SCOPE(TRACE_SCROLL_CONFIG);
      lines_to_scroll = (int)(visible_lines -
                              lisp_get_size_t("next-screen-context-lines", 2));
    }
    if (lines_to_scroll < 1)
      lines_to_scroll = 1;
  } else if (raw_prefix_arg && arg < 0) {
    // C-u - prefix: scroll up by nearly full screen
    scroll_up_command();
    return;
  } else if (arg < 0) {
    // Negative ARG: scroll up
    set_prefix_arg(-arg);
    scroll_up_command();
    set_prefix_arg(arg); // Restore
    return;
  } else {
    // Explicit positive ARG: scroll that many lines
    lines_to_scroll = arg;
  }

  float max_x =
      selected_frame->wm.selected->width -
      (selected_frame->left_fringe_width + selected_frame->right_fringe_width);
  size_t cursor_line = 0;
  if (!scroll_cached_visual_metrics(current_buffer, font, max_x,
                                    selected_frame->wm.selected->point,
                                    &cursor_line, NULL))
    cursor_line = scroll_cursor_visual_line(
        current_buffer, selected_frame->wm.selected->point, font, max_x);
  rope_iter_t iter;
  uint32_t ch;
  float x = 0.0f;

  float cursor_y = cursor_line * line_height;

  // Try to scroll
  float new_scroll =
      selected_frame->wm.selected->scrolly - (lines_to_scroll * line_height);

  // Check if we can scroll
  if (new_scroll < 0) {
    // Can't scroll further
    // Check if we're already at beginning of buffer
    if (selected_frame->wm.selected->point == 0) {
      message("Beginning of buffer");
      return;
    }

    // Move point instead
    if (manually_set) {
      // Move by ARG lines backward
      size_t new_point = selected_frame->wm.selected->point;
      rope_iter_t move_iter;
      rope_iter_init(&move_iter, current_buffer->rope, new_point);

      int lines_moved = 0;
      while (lines_moved < lines_to_scroll &&
             rope_iter_prev_char(&move_iter, &ch)) {
        if (ch == '\n') {
          lines_moved++;
          if (lines_moved == lines_to_scroll) {
            new_point = move_iter.char_pos;
            break;
          }
        }
        new_point = move_iter.char_pos;
      }
      rope_iter_destroy(&move_iter);

      set_point(new_point);
    } else {
      // Move to beginning of buffer
      set_point(0);
    }

    // Clamp scroll to 0
    selected_frame->wm.selected->scrolly = 0;
  } else {
    // Can scroll normally
    selected_frame->wm.selected->scrolly = new_scroll;

    // Check if cursor is now off-screen (below the visible area)
    float cursor_relative_y = cursor_y - selected_frame->wm.selected->scrolly;

    if (cursor_relative_y >= usable_height) {
      // Cursor scrolled off bottom, move it to bottom of window
      size_t bottom_line = (size_t)((selected_frame->wm.selected->scrolly +
                                     usable_height - line_height) /
                                    line_height);

      // Find character position for that line
      rope_iter_init(&iter, current_buffer->rope, 0);
      size_t current_line = 0;
      size_t pos = 0;
      x = 0;

      while (rope_iter_next_char(&iter, &ch)) {
        if (current_line == bottom_line) {
          break;
        }

        if (ch == '\n') {
          current_line++;
          x = 0;
        } else {
          float char_width = character_width(font, ch);
          if (x + char_width > max_x) {
            current_line++;
            x = 0;
          }

          Character *char_info = font_get_character(font, ch);
          if (char_info) {
            x += char_info->ax;
          }
        }
        pos = iter.char_pos;
      }
      rope_iter_destroy(&iter);

      set_point(pos);
    }
  }
}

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
  bool raw_prefix_arg = get_raw_prefix_arg();

  float target_line_float;

  if (!argument_manually_set && !raw_prefix_arg) {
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
  size_t target_visual_line = (size_t)(target_y / line_height);

  // Now find the character at the START of that visual line
  rope_iter_t iter;
  rope_iter_init(&iter, current_buffer->rope, 0);

  uint32_t ch;
  size_t current_visual_line = 0;
  size_t line_start_pos = 0;
  float x = 0;
  float max_x =
      selected_frame->wm.selected->width -
      (selected_frame->left_fringe_width + selected_frame->right_fringe_width);

  // Iterate through buffer, tracking visual line starts
  while (rope_iter_next_char(&iter, &ch)) {
    // Check if we've reached the target visual line
    if (current_visual_line == target_visual_line) {
      set_point(line_start_pos);
      rope_iter_destroy(&iter);
      return;
    }

    if (ch == '\n') {
      current_visual_line++;
      x = 0;
      line_start_pos = iter.char_pos; // Next line starts after newline
    } else {
      float char_width = character_width(font, ch);
      if (x + char_width > max_x) {
        // Line wrap
        current_visual_line++;
        x = 0;
        // The current character starts the new wrapped line
        line_start_pos = iter.char_pos - 1;
      }

      Character *char_info = font_get_character(font, ch);
      if (char_info) {
        x += char_info->ax;
      }
    }
  }

  rope_iter_destroy(&iter);

  // If we didn't find the target line (beyond end of buffer),
  // go to end of buffer
  size_t buffer_len = rope_char_length(current_buffer->rope);
  set_point(buffer_len);
}

void move_to_window_line_top_bottom() {
  if (is_minibuffer_window(selected_frame->wm.selected))
    return;

  // If argument was manually set, just call move_to_window_line with that
  // argument
  if (argument_manually_set) {
    move_to_window_line();
    return;
  }

  static Window *last_window = NULL;

  // Reset cycle if we're in a different window
  if (last_window != selected_frame->wm.selected) {
    recenter_positions = 0;
    last_window = selected_frame->wm.selected;
  }

  // Save current arg state
  bool saved_prefix_set = prefix_arg_is_set();
  int saved_arg = get_prefix_arg();
  bool saved_manually_set = argument_manually_set;

  // Set appropriate arg for move_to_window_line based on cycle state
  switch (recenter_positions) {
  case 0: // Middle
    argument_manually_set = false;
    move_to_window_line();
    recenter_positions = 1;
    break;

  case 1: // Top
    set_prefix_arg(0);
    argument_manually_set = true;
    move_to_window_line();
    recenter_positions = 2;
    break;

  case 2: // Bottom (last visible line)
    set_prefix_arg(-1);
    argument_manually_set = true;
    move_to_window_line();
    recenter_positions = 0; // Cycle back to middle
    break;
  }

  // Restore arg state
  if (saved_prefix_set)
    set_prefix_arg(saved_arg);
  else
    clear_prefix_arg();
  argument_manually_set = saved_manually_set;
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
  size_t buf_len = rope_char_length(buffer->rope);
  static Lisp s_display = 0;
  Lisp display_sym = lisp_cached_symbol(&s_display, "display");

  // Get default face font
  Face *default_face = get_face(FACE_DEFAULT);
  Font *default_font =
      default_face ? get_buffer_face_font(buffer, default_face) : NULL;
  if (!default_font)
    return 0;

  float line_height = default_font->ascent + default_font->descent;
  float max_x = win->width - (selected_frame->left_fringe_width +
                              selected_frame->right_fringe_width);

  // Get truncate-lines setting
  static Lisp s_truncate_lines = 0;
  Lisp truncate_lines_val = buffer_local_value(
      lisp_cached_symbol(&s_truncate_lines, "truncate-lines"), buffer);
  bool truncate_lines = lisp_is_true(truncate_lines_val);

  // Get tab width from Scheme
  static Lisp s_tab_width = 0;
  Lisp tab_width_val =
      buffer_local_value(lisp_cached_symbol(&s_tab_width, "tab-width"), buffer);
  int tab_width = lisp_to_int(tab_width_val);
  Character *space = font_get_character(default_font, ' ');
  float column_width = space ? space->ax : selected_frame->column_width;
  if (column_width <= 0.0f)
    column_width = selected_frame->column_width;
  float tab_pixel_width = tab_width * column_width;

  // Calculate starting position (same as draw_buffer)
  float scroll_offset_y = 0;
  size_t start_pos = 0;
  if (!win->is_minibuffer) {
    start_pos = find_start_position(buffer, win, &scroll_offset_y);
  }

  // Apply horizontal scroll offset for truncate-lines
  float scroll_offset_x =
      (!win->is_minibuffer && truncate_lines) ? win->scrollx : 0;

  // Calculate buffer coordinates (matching draw_buffer exactly)
  float start_x = win->x + selected_frame->left_fringe_width;
  float start_y =
      win->y + win->height - default_font->ascent + default_font->descent;

  float line_start_x = start_x - scroll_offset_x;
  float x = line_start_x;
  float y =
      start_y + (!win->is_minibuffer ? win->scrolly : 0) - scroll_offset_y;

  Font *modeline_font = get_face_font(default_face);
  float modeline_height = window_modeline_height(
      win,
      modeline_font ? modeline_font->ascent + modeline_font->descent : 0.0f);
  float window_bottom = win->y + modeline_height;

  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, start_pos);

  uint32_t ch;
  size_t i = start_pos;
  size_t best_pos = start_pos;
  float current_line_height = line_height;
  bool on_target_line = false;
  size_t current_line_end = start_pos;
  size_t last_visible_pos = start_pos;
  int memo_face_id = -1;
  Font *memo_font = NULL;

  while (rope_iter_next_char(&iter, &ch)) {
    // Get face and font for this character
    int face_id = get_text_property_face(buffer, i);
    Face *face = face_for_id(face_id, default_face);

    // Memoise the last (face_id -> font) resolution: face runs are long, so
    // this turns a font-registry walk per character into one per run.
    if (face_id != memo_face_id) {
      memo_face_id = face_id;
      memo_font = get_buffer_face_font(buffer, face);
      if (!memo_font)
        memo_font = default_font;
    }
    Font *char_font = memo_font;

    // Track maximum line height
    float font_height = char_font->ascent + char_font->descent;
    if (font_height > current_line_height) {
      current_line_height = font_height;
    }

    // Stop if we've scrolled past the visible area
    if (y < window_bottom - current_line_height) {
      break;
    }

    last_visible_pos = i;

    if (ch == '\n') {
      // Calculate line bounds
      float line_top = y - (char_font->descent * 2) +
                       (char_font->ascent + char_font->descent);
      float line_bottom = y - (char_font->descent * 2);

      // Check if click is on this line (past end of line content)
      if (click_y >= line_bottom && click_y <= line_top) {
        rope_iter_destroy(&iter);
        // Return the position BEFORE the newline if we're on target line
        return on_target_line ? current_line_end : i;
      }

      // Move to next line
      x = line_start_x;
      y -= current_line_height;
      current_line_height = line_height;
      best_pos = i + 1;
      on_target_line = false;
      current_line_end = i + 1;

    } else {
      // Calculate the actual character width we'll use for advancement
      // This MUST match what draw_buffer does
      float char_advance;
      if (ch == '\t') {
        // Check for display property override (space :align-to N)
        Lisp display_prop = get_text_property(buffer, i, display_sym);
        if (lisp_is_pair(display_prop) &&
            lisp_is_symbol(lisp_car(display_prop))) {
          char *head_str = lisp_to_locale_string(
              lisp_symbol_to_string(lisp_car(display_prop)));
          bool is_space_spec = strcmp(head_str, "space") == 0;
          free(head_str);

          if (is_space_spec) {
            Lisp plist = lisp_cdr(display_prop);
            char_advance = tab_pixel_width; // fallback
            while (lisp_is_pair(plist) && lisp_is_pair(lisp_cdr(plist))) {
              Lisp key = lisp_car(plist);
              Lisp val = lisp_cadr(plist);
              if (lisp_is_symbol(key)) {
                char *key_str =
                    lisp_to_locale_string(lisp_symbol_to_string(key));
                if (strcmp(key_str, ":align-to") == 0 && lisp_is_number(val)) {
                  float target_x = start_x + (float)lisp_to_double(val);
                  char_advance = target_x - x;
                  if (char_advance < 0)
                    char_advance = 0;
                } else if (strcmp(key_str, ":width") == 0 &&
                           lisp_is_number(val)) {
                  char_advance = (float)lisp_to_double(val) * column_width;
                }
                free(key_str);
              }
              plist = lisp_cddr(plist);
            }
          } else {
            char_advance = tab_pixel_width;
          }
        } else {
          char_advance = tab_pixel_width;
        }
      } else {
        // Regular characters use their actual advance from the font
        Character *char_info = font_get_character(char_font, ch);
        char_advance =
            char_info ? char_info->ax : character_width(char_font, ch);
      }

      // Handle truncation mode
      if (truncate_lines) {
        // Skip rest of line if we're past the right edge
        if (x > start_x + max_x) {
          while (rope_iter_next_char(&iter, &ch) && ch != '\n') {
            i++;
            last_visible_pos = i;
          }
          if (ch == '\n') {
            x = line_start_x;
            y -= current_line_height;
            current_line_height = line_height;
            best_pos = i + 1;
            current_line_end = i + 1;
          }
          i++;
          continue;
        }

        // Skip characters off the left edge
        if (x + char_advance < start_x) {
          x += char_advance;
          i++;
          continue;
        }
      } else {
        // Handle line wrapping
        if (x + char_advance > start_x + max_x) {
          // Calculate line bounds before wrapping
          float line_top = y - (char_font->descent * 2) +
                           (char_font->ascent + char_font->descent);
          float line_bottom = y - (char_font->descent * 2);

          // If click was on the line we just finished
          if (on_target_line && click_y >= line_bottom && click_y <= line_top) {
            rope_iter_destroy(&iter);
            return current_line_end;
          }

          // Wrap to next line
          x = start_x;
          y -= current_line_height;
          current_line_height = line_height;
          on_target_line = false;
          current_line_end = i;

          // Stop if wrapped past visible area
          if (y < window_bottom - current_line_height) {
            break;
          }
        }
      }

      // Calculate character bounds
      float char_top = y - (char_font->descent * 2) +
                       (char_font->ascent + char_font->descent);
      float char_bottom = y - (char_font->descent * 2);

      // Check if click Y is on this line
      if (click_y >= char_bottom && click_y <= char_top) {
        on_target_line = true;
        current_line_end = i + 1;

        // Character region is from x (left edge) to x + char_advance (right
        // edge)
        float char_left = x;
        float char_right = x + char_advance;

        // If click is within this character's bounds, return position i
        if (click_x >= char_left && click_x < char_right) {
          rope_iter_destroy(&iter);
          return i;
        }
      }

      // Advance X position by the actual character advance
      x += char_advance;
    }

    i++;
  }

  rope_iter_destroy(&iter);

  // If we've seen the end of the buffer, clicking below goes to its end.
  if (buf_len == 0 || last_visible_pos >= buf_len - 1 || i >= buf_len) {
    // We've seen the end of the buffer, so clicking below should go to the end
    return buf_len;
  }

  // Otherwise, clamp best position to buffer length
  if (best_pos > buf_len) {
    best_pos = buf_len;
  }

  return best_pos;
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
