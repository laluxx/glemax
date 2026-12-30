#include "popup.h"
#include "undo.h"
#include "hooks.h"
#include "text_input.h"
#include "buffer.h"
#include "keystrokes.h"
#include "which_key.h"
#include "context.h"
#include "edit.h"
#include "faces.h"
#include "font.h"
#include "frame.h"
#include "fringe.h"
#include "glemax.h"
#include "input.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "modeline.h"
#include "modeline_drag.h"
#include "monad_image.h"
#include "profiler_native.h"
#include "mouse_wheel.h"
#include "obsidian.h"
#include "paren.h"
#include "event_loop.h"
#include "renderer.h"
#include "resize_policy.h"
#include "trace.h"
#include "util.h"
#include "window.h"
#include "vertico.h"
#include "wm.h"
#include <errno.h>
#include <inttypes.h>
#include <locale.h>
#include <signal.h>
#include <stdlib.h>
#include <sys/select.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

#define ROPE_IMPLEMENTATION
#include "rope.h"

static bool ensure_cache_directory(const char *path) {
  if (mkdir(path, 0700) == 0)
    return true;
  if (errno != EEXIST)
    return false;
  struct stat info;
  return stat(path, &info) == 0 && S_ISDIR(info.st_mode);
}

static bool project_root_from_executable(char *root, size_t capacity) {
#if defined(__linux__)
  char executable[4096];
  ssize_t length =
      readlink("/proc/self/exe", executable, sizeof(executable) - 1);
  if (length <= 0 || (size_t)length >= sizeof(executable) - 1)
    return false;
  executable[length] = '\0';
  char *separator = strrchr(executable, '/');
  if (!separator)
    return false;
  *separator = '\0';

  for (int depth = 0; depth < 5; depth++) {
    char marker[4096];
    int written =
        snprintf(marker, sizeof(marker), "%s/lisp/subr.mon", executable);
    struct stat info;
    if (written > 0 && (size_t)written < sizeof(marker) &&
        stat(marker, &info) == 0 && S_ISREG(info.st_mode)) {
      written = snprintf(root, capacity, "%s", executable);
      return written > 0 && (size_t)written < capacity;
    }
    separator = strrchr(executable, '/');
    if (!separator || separator == executable)
      break;
    *separator = '\0';
  }
#else
  (void)root;
  (void)capacity;
#endif
  return false;
}

static void configure_project_monad_cache(void) {
  char project_root[4096];
  bool have_project_root =
      project_root_from_executable(project_root, sizeof(project_root));
  if (have_project_root)
    setenv("GLEMAX_PROJECT_ROOT", project_root, 1);

  const char *repl_cache = getenv("MONAD_REPL_CACHE_DIR");
  const char *core_cache = getenv("MONAD_CORE_CACHE");
  const char *monad_core = getenv("MONAD_CORE");
  bool need_repl_cache = !repl_cache || !repl_cache[0];
  bool need_core_cache = !core_cache || !core_cache[0];
  bool need_monad_core = !monad_core || !monad_core[0];
  if (!need_monad_core) {
    struct stat info;
    if (stat(monad_core, &info) != 0 || !S_ISDIR(info.st_mode))
      setenv("GLEMAX_DISABLE_MONAD_CORE", "1", 1);
  }
  if (!need_repl_cache && !need_core_cache && !need_monad_core)
    return;

  if (!have_project_root)
    return;

  if (need_monad_core) {
    char core_candidate[4096];
    char core_path[4096];
    struct stat info;
    int written = snprintf(core_candidate, sizeof(core_candidate),
                           "%s/../monadc/core", project_root);
    if (written > 0 && (size_t)written < sizeof(core_candidate) &&
        realpath(core_candidate, core_path) && stat(core_path, &info) == 0 &&
        S_ISDIR(info.st_mode))
      setenv("MONAD_CORE", core_path, 0);
  }
  if (!need_repl_cache && !need_core_cache)
    return;

  char cache_root[4096];
  char project_cache[4096];
  int written =
      snprintf(cache_root, sizeof(cache_root), "%s/.cache", project_root);
  if (written <= 0 || (size_t)written >= sizeof(cache_root) ||
      !ensure_cache_directory(cache_root))
    return;
  written =
      snprintf(project_cache, sizeof(project_cache), "%s/glemax", cache_root);
  if (written <= 0 || (size_t)written >= sizeof(project_cache) ||
      !ensure_cache_directory(project_cache))
    return;

  if (need_repl_cache)
    setenv("MONAD_REPL_CACHE_DIR", project_cache, 0);
  if (need_core_cache) {
    char core_cache_path[4096];
    written = snprintf(core_cache_path, sizeof(core_cache_path), "%s/core",
                       project_cache);
    if (written > 0 && (size_t)written < sizeof(core_cache_path))
      setenv("MONAD_CORE_CACHE", core_cache_path, 0);
  }
}

// The frame whose OS window produced the current input event, if any.
static Frame *event_frame(void) {
  return frame_from_oswin(obs_current_event_window());
}

/* The editor owns SIGINT.  Defer shutdown to the main loop so kill hooks and
 * renderer/window cleanup run outside the signal context. */
static void terminal_interrupt_handler(int signal_number) {
  (void)signal_number;
  should_quit = 1;
}

static void install_terminal_interrupt_handler(void) {
  struct sigaction action = {0};
  action.sa_handler = terminal_interrupt_handler;
  sigemptyset(&action.sa_mask);
  sigaction(SIGINT, &action, NULL);
}

uint32_t sw = 500;
uint32_t sh = 500;

typedef struct {
  bool enabled;
  uint64_t count;
  uint64_t before_ns;
  uint64_t after_ns;
  uint64_t before_state_ns;
  uint64_t before_event_ns;
  uint64_t before_hook_ns;
  uint64_t before_pointer_ns;
  uint64_t command_ns;
  uint64_t after_view_ns;
  uint64_t after_reset_blink_ns;
  uint64_t after_scroll_ns;
  uint64_t after_command_ns;
  uint64_t after_prefix_ns;
  uint64_t after_goal_ns;
  uint64_t after_state_ns;
  uint64_t after_hook_ns;
  uint64_t interactive_command_name_cache_hits;
} KeyHotpathProfile;

static KeyHotpathProfile key_hotpath_profile;

static void key_hotpath_profile_start(void) {
  key_hotpath_profile.enabled = true;
  if (getenv("GLEMAX_PROFILE_KEY_EVENTS"))
    fprintf(stderr, "key-hotpath GUI event profiling enabled\n");
  wm_reset_scroll_profile();
  show_paren_reset_profile();
  edit_reset_hotpath_profile();
  buffer_reset_hotpath_profile();
  undo_reset_hotpath_profile();
  hooks_reset_profile();
  lisp_reset_interactive_hotpath_profile();
  glemax_monad_image_reset_binding_enumeration_count();
}

static uint64_t key_hotpath_now_ns(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + (uint64_t)ts.tv_nsec;
}

static Lisp binding_scheme_proc(const KeyChordBinding *binding) {
  /* The keymap retains the command identity.  Borrow it here: converting
   * through scheme_proc_for_monad_value() retained a new object-space
   * reference on every keypress and leaked the hot path's command value. */
  return keychord_binding_command(binding);
}

/* Buffer-local visual motion state is touched after almost every command.
 * Keep the interned Monad symbol instead of allocating/retaining a fresh
 * symbol at the end of each key event. */
static LispBindingCache this_command_binding;
static LispBindingCache this_command_event_binding;
static LispBindingCache last_command_binding;
static LispBindingCache last_command_event_binding;
static LispBindingCache last_nonmenu_event_binding;
static LispBindingCache pointer_visible_binding;
static const char *binding_command_name(const KeyChordBinding *binding,
                                        Lisp command, char **owned);

/* Keychord hooks bracket an action, and actions can enter a recursive edit.
 * Nested key events may mutate/reallocate the very map entry passed to the
 * outer after-hook. Keep an owned, reentrant snapshot instead of retaining
 * that borrowed entry across user code. */
typedef struct {
  Lisp command;
  size_t point; // Before the command
  Buffer *buffer;
  char *long_name;
  char inline_name[128];
  uint64_t event_start_ns;
  uint64_t command_start_ns;
} KeyCommandSnapshot;

static KeyCommandSnapshot *key_command_snapshots;
static size_t key_command_snapshot_count;
static size_t key_command_snapshot_capacity;

/* A command is known by its name, as in Emacs, if it has one. */
static Lisp command_symbol(const char *name, Lisp command) {
  bool bound = false;
  Lisp function = name && *name ? lisp_lookup(name, &bound) : NULL;
  bool named = bound && lisp_is_procedure(function);
  lisp_drop(&function);
  return named ? lisp_symbol(name) : lisp_own(command);
}

static KeyCommandSnapshot *
key_command_snapshot_push(const KeyChordBinding *binding) {
  if (key_command_snapshot_count == key_command_snapshot_capacity) {
    size_t capacity =
        key_command_snapshot_capacity ? key_command_snapshot_capacity * 2 : 8;
    KeyCommandSnapshot *grown =
        realloc(key_command_snapshots, capacity * sizeof(*grown));
    if (!grown)
      return NULL;
    key_command_snapshots = grown;
    key_command_snapshot_capacity = capacity;
  }
  Lisp command = binding_scheme_proc(binding);
  char *owned_name = NULL;
  const char *name = binding_command_name(binding, command, &owned_name);
  size_t name_length = name ? strlen(name) : 0;
  char *long_name = NULL;
  if (name_length >= sizeof(key_command_snapshots[0].inline_name))
    long_name = malloc(name_length + 1);
  if (name_length >= sizeof(key_command_snapshots[0].inline_name) &&
      !long_name) {
    free(owned_name);
    return NULL;
  }
  KeyCommandSnapshot *snapshot =
      &key_command_snapshots[key_command_snapshot_count++];
  snapshot->command = command_symbol(name, command);
  snapshot->point = current_buffer ? current_buffer->pt : 0;
  snapshot->buffer = current_buffer;
  snapshot->long_name = long_name;
  if (long_name)
    memcpy(long_name, name, name_length + 1);
  else if (name)
    memcpy(snapshot->inline_name, name, name_length + 1);
  else
    snapshot->inline_name[0] = '\0';
  free(owned_name);
  return snapshot;
}

static const char *
key_command_snapshot_name(const KeyCommandSnapshot *snapshot) {
  if (!snapshot)
    return NULL;
  return snapshot->long_name        ? snapshot->long_name
         : snapshot->inline_name[0] ? snapshot->inline_name
                                    : NULL;
}

static void key_command_snapshot_pop(void) {
  if (!key_command_snapshot_count)
    return;
  KeyCommandSnapshot *snapshot =
      &key_command_snapshots[--key_command_snapshot_count];
  lisp_drop(&snapshot->command);
  free(snapshot->long_name);
  snapshot->long_name = NULL;
  snapshot->inline_name[0] = '\0';
}

static bool command_name_is(const char *actual, const char *expected) {
  return actual && expected && strcmp(actual, expected) == 0;
}

static const char *binding_command_name(const KeyChordBinding *binding,
                                        Lisp command, char **owned) {
  const char *name = keychord_binding_command_name(binding);
  if (name) {
    if (key_hotpath_profile.enabled)
      key_hotpath_profile.interactive_command_name_cache_hits++;
    return name;
  }
  *owned = lisp_proc_name(command);
  return *owned;
}

/* The key that ended the sequence NOTATION. */
static const char *final_key(const char *notation) {
  const char *space = notation ? strrchr(notation, ' ') : NULL;
  const char *key = space && space[1] ? space + 1 : notation;
  return key && *key == TYPED_KEY ? typed_text() : key;
}

static void define_event(LispBindingCache *binding, const char *variable,
                         const char *key) {
  /* As in Emacs, a key that types a character is this character. */
  static const struct {
    const char *name;
    int character;
  } named[] = {{"RET", 13}, {"TAB", 9}, {"SPC", 32}, {"ESC", 27}, {"DEL", 127}};
  int character = key && key[0] && !key[1] ? (unsigned char)key[0] : 0;
  for (size_t i = 0; key && !character && i < sizeof(named) / sizeof(*named);
       i++)
    if (strcmp(key, named[i].name) == 0)
      character = named[i].character;
  lisp_c_define_cached(binding, variable,
                       character ? lisp_from_char(character)
                                 : lisp_from_locale_string(key ? key : ""));
}

static void before_keychord_hook(const char *notation,
                                 KeyChordBinding *binding) {
  uint64_t profile_start =
      key_hotpath_profile.enabled ? key_hotpath_now_ns() : 0;
  glemax_profile_leave(0);
  glemax_forget_error();
  (void)glemax_profile_enter("command-execute");
  if (binding && binding->action_type == ACTION_C_FUNCTION &&
      binding->command_name)
    (void)glemax_profile_enter(binding->command_name);
  clear_minibuffer_message();
  which_key_hide();
  // Reset idle timers before dispatching the command.  Show Paren uses a
  // repeating idle timer and must wait for a genuinely quiet editor.
  lisp_note_activity();

  KeyCommandSnapshot *snapshot = key_command_snapshot_push(binding);
  if (key_hotpath_profile.enabled && snapshot)
    snapshot->event_start_ns = profile_start;
  prefix_arg_begin_command(key_command_snapshot_name(snapshot));
  Lisp this_command = snapshot ? snapshot->command : LISP_NIL;
  lisp_c_define_cached(&this_command_binding, "this-command",
                       lisp_own(this_command));
  static LispBindingCache real_this_command_binding;
  lisp_c_define_cached(&real_this_command_binding, "real-this-command",
                       lisp_own(this_command));
  uint64_t phase = key_hotpath_profile.enabled ? key_hotpath_now_ns() : 0;
  if (key_hotpath_profile.enabled)
    key_hotpath_profile.before_state_ns += phase - profile_start;

  static LispBindingCache this_command_keys_binding;
  lisp_c_define_cached(&this_command_keys_binding, "this-command--keys",
                       lisp_string(notation ? notation : ""));
  notation = final_key(notation);
  define_event(&this_command_event_binding, "this-command-event", notation);
  define_event(&last_command_event_binding, "last-command-event", notation);
  define_event(&last_nonmenu_event_binding, "last-nonmenu-event", notation);
  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.before_event_ns += now - phase;
    phase = now;
  }

  undo_before_command(key_command_snapshot_name(snapshot),
                      key_command_snapshot_count);

  // Match Emacs' command-loop ordering.  Transient keymaps use this hook
  // after the command has been selected but before it is invoked.
  run_hook("pre-command-hook");
  /* A pre-command hook may itself enter a recursive edit, moving the
   * snapshot stack. Reacquire the top frame before using its inline name. */
  snapshot = key_command_snapshot_count
                 ? &key_command_snapshots[key_command_snapshot_count - 1]
                 : NULL;
  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.before_hook_ns += now - phase;
    phase = now;
  }

  // Retain the canonical final key notation for self-insert and help echo
  // messages that optionally annotate the invoked command.
  last_notation = notation;

  if (lisp_hot_bool(LISP_HOT_BOOL_POINTER_POLICY) &&
      lisp_hot_bool(LISP_HOT_BOOL_POINTER_VISIBLE)) {
    /* Batch/key-loop probes have no GLFW window.  Keep the logical
     * pointer state transition, but avoid entering Obsidian's diagnostic
     * path on every first headless event. */
    if (obs_window_glfw(obs_current_event_window()))
      hideCursor();
    lisp_c_define_cached(&pointer_visible_binding, "pointer-visible", LISP_NIL);
  }
  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.before_pointer_ns += now - phase;
  }
  if (key_hotpath_profile.enabled) {
    uint64_t command_start_ns = key_hotpath_now_ns();
    key_hotpath_profile.before_ns += command_start_ns - profile_start;
    if (snapshot)
      snapshot->command_start_ns = command_start_ns;
  }
}

static void after_keychord_hook(const char *notation,
                                KeyChordBinding *binding) {
  (void)binding; /* The entry may have changed during a recursive edit. */
  glemax_profile_leave(1);
  KeyCommandSnapshot *dispatch_snapshot =
      key_command_snapshot_count
          ? &key_command_snapshots[key_command_snapshot_count - 1]
          : NULL;
  uint64_t command_start_ns =
      dispatch_snapshot ? dispatch_snapshot->command_start_ns : 0;
  uint64_t command_end_ns = 0;
  if (key_hotpath_profile.enabled) {
    command_end_ns = key_hotpath_now_ns();
    if (command_start_ns)
      key_hotpath_profile.command_ns += command_end_ns - command_start_ns;
  }
  uint64_t profile_start =
      key_hotpath_profile.enabled ? key_hotpath_now_ns() : 0;
  reset_cursor_blink(current_buffer);
  if (selected_frame && selected_frame->wm.selected &&
      !selected_frame->wm.selected->is_minibuffer)
    buffer_note_visited(selected_frame->wm.selected->buffer);
  if (dispatch_snapshot && dispatch_snapshot->buffer == current_buffer &&
      !lisp_get_bool("disable-point-adjustment", false))
    leave_hidden_text(dispatch_snapshot->point);
  uint64_t view_phase = key_hotpath_profile.enabled ? key_hotpath_now_ns() : 0;
  if (key_hotpath_profile.enabled)
    key_hotpath_profile.after_reset_blink_ns =
        key_hotpath_now_ns() - profile_start;
  update_windows_scroll();
  uint64_t phase = key_hotpath_profile.enabled ? key_hotpath_now_ns() : 0;
  if (key_hotpath_profile.enabled) {
    key_hotpath_profile.after_scroll_ns = phase - view_phase;
    key_hotpath_profile.after_view_ns += phase - profile_start;
  }
  /* Convert the live Monad procedure once for this command.  Repeatedly
   * wrapping the same image closure for every prefix/undo/motion check was
   * a measurable source of typing latency. */
  KeyCommandSnapshot *snapshot =
      key_command_snapshot_count
          ? &key_command_snapshots[key_command_snapshot_count - 1]
          : NULL;
  Lisp command = snapshot ? snapshot->command : LISP_NIL;
  const char *command_name = key_command_snapshot_name(snapshot);
  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.after_command_ns += now - phase;
    phase = now;
  }

  /* update_region_highlight(current_buffer); */ // HERE

  if (!command_name_is(command_name, "recenter-top-bottom") &&
      !command_name_is(command_name, "move-to-window-line-top-bottom"))
    recenter_positions = 0;

  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.after_prefix_ns += now - phase;
    phase = now;
  }

  if (!command_name_is(command_name, "next-line") &&
      !command_name_is(command_name, "previous-line")) {
    update_goal_column();
    clear_line_move_visual_goal_x();
  }
  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.after_goal_ns += now - phase;
    phase = now;
  }

  last_command_was_kill = killed_by_this_command;
  killed_by_this_command = false;
  /* What the command has set `this-command' to is what counts. */
  static LispBindingCache real_last_command_binding;
  lisp_c_define_cached(&real_last_command_binding, "real-last-command",
                       lisp_own(command));
  lisp_drop(&last_command);
  last_command = lisp_lookup("this-command", NULL);
  lisp_c_define_cached(&last_command_binding, "last-command",
                       lisp_own(last_command));

  define_event(&last_command_event_binding, "last-command-event",
               final_key(notation));
  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.after_state_ns += now - phase;
    phase = now;
  }

  // Run post-command-hook
  run_hook("post-command-hook");
  undo_after_command(key_command_snapshot_count);
  window_note_used(selected_frame->wm.selected);
  prefix_arg_end_command();
  // This event is limited to key-dispatched commands.  UI pointer events also
  // use post-command-hook for renderer refreshes and must not replay command
  // documentation from the previous key.
  Lisp function = lisp_is_symbol(command) && !lisp_nil_p(command)
                      ? lisp_call_named("indirect-function", 1, &command)
                      : lisp_own(command);
  Lisp command_documentation = lisp_procedure_documentation(function);
  lisp_drop(&function);
  run_hook1("post-key-command-hook", command_documentation);
  lisp_drop(&command_documentation);

  if (key_hotpath_profile.enabled) {
    uint64_t now = key_hotpath_now_ns();
    key_hotpath_profile.after_hook_ns += now - phase;
    key_hotpath_profile.after_ns += now - profile_start;
    key_hotpath_profile.count++;
    if (getenv("GLEMAX_PROFILE_KEY_EVENTS")) {
      KeyCommandSnapshot *profile_snapshot =
          key_command_snapshot_count
              ? &key_command_snapshots[key_command_snapshot_count - 1]
              : NULL;
      const char *name = key_command_snapshot_name(profile_snapshot);
      uint64_t event_start =
          profile_snapshot ? profile_snapshot->event_start_ns : 0;
      uint64_t command_start =
          profile_snapshot ? profile_snapshot->command_start_ns : 0;
      fprintf(stderr,
              "key-event key=%s command=%s before_ms=%.3f command_ms=%.3f "
              "after_ms=%.3f (point %.3f scroll %.3f) total_ms=%.3f\n",
              notation ? notation : "?", name ? name : "<unbound>",
              (command_start >= event_start
                   ? (command_start - event_start) / 1000000.0
                   : 0.0),
              (command_end_ns >= command_start
                   ? (command_end_ns - command_start) / 1000000.0
                   : 0.0),
              (now - profile_start) / 1000000.0,
              key_hotpath_profile.after_reset_blink_ns / 1000000.0,
              key_hotpath_profile.after_scroll_ns / 1000000.0,
              (event_start && now >= event_start
                   ? (now - event_start) / 1000000.0
                   : 0.0));
    }
  }
  key_command_snapshot_pop();
  glemax_profile_leave(0);
}

/* What happens around the commands that keys run, with or without a window. */
static void register_command_loop(void) {
  keychord_set_prefix_capture_enabled(false); // Commands read C-u
  register_before_keychord_hook(before_keychord_hook);
  register_after_keychord_hook(after_keychord_hook);
}

static GLFWcursor *arrow_cursor = NULL;
static GLFWcursor *hresize_cursor = NULL;
static GLFWcursor *vresize_cursor = NULL;
static GLFWcursor *current_cursor = NULL;

static void init_cursors() {
  arrow_cursor = createStandardCursor(ARROW_CURSOR);
  hresize_cursor = createStandardCursor(HRESIZE_CURSOR);
  vresize_cursor = createStandardCursor(VRESIZE_CURSOR);
  current_cursor = arrow_cursor; // Set initial cursor
}

static bool is_descendant_of(Window *node, Window *target);

static const char *mouse_button_name(int button) {
  return button == MOUSE_BUTTON_LEFT     ? "mouse-1"
         : button == MOUSE_BUTTON_MIDDLE ? "mouse-2"
         : button == MOUSE_BUTTON_RIGHT  ? "mouse-3"
                                         : NULL;
}

/* The window whose mode line is at X, Y, or NULL. */
static Window *mode_line_window_at(float x, float y) {
  Window *window = window_at_pos(x, y);
  if (!window || window->is_minibuffer ||
      !modeline_format_visible(window->buffer))
    return NULL;
  Font *font = get_face_font(get_face(FACE_DEFAULT));
  return y >= window->y && y < window->y + font->ascent + font->descent
             ? window
             : NULL;
}

static void select_clicked_window(Window *window) {
  WindowManager *wm = &selected_frame->wm;
  if (window == wm->selected)
    return;
  wm->selected->point = current_buffer->pt;
  wm->selected->is_selected = false;
  window->is_selected = true;
  wm->selected = window;
  current_buffer = window->buffer;
  current_buffer->pt = window->point;
}

/* Do what a click of BUTTON on WINDOW's mode line at X does.  A command bound
 * to the text there runs with the window temporarily selected. */
static void click_mode_line(Window *window, float x, int button) {
  Window *previous = selected_frame->wm.selected;
  const char *command =
      mode_line_span_command(mode_line_span_at(window, x),
                             mouse_button_name(button));
  bool temporary = command != NULL;
  if (!command)
    command = button == MOUSE_BUTTON_MIDDLE  ? "delete-other-windows"
              : button == MOUSE_BUTTON_RIGHT ? "delete-window"
                                             : NULL;
  char *name = command ? strdup(command) : NULL;
  select_clicked_window(window);
  if (name) {
    Lisp volatile function = lisp_lookup(name, NULL);
    if (lisp_is_procedure(function))
      LISP_PROTECT(
          frame, { call_interactively(function); },
          {
            char *error = lisp_take_error();
            message("%s", error ? error : "Error");
            free(error);
          });
    Lisp called = function;
    lisp_drop(&called);
    free(name);
    if (temporary && selected_frame->wm.selected == window &&
        is_descendant_of(selected_frame->wm.root, previous))
      select_clicked_window(previous);
  }
  selected_frame->mode_line_hover = NULL;
  lisp_note_activity();
  run_hook("post-command-hook");
}

/* Highlight the mode line text under the pointer and explain it. */
static void hover_mode_line(float x, float y) {
  Window *window = mode_line_window_at(x, y);
  ModeLineSpan *span = window ? mode_line_span_at(window, x) : NULL;
  if (span && span->mouse_face_id < 0 && !span->help_echo)
    span = NULL;
  Frame *frame = selected_frame;
  Window *hovered = span ? window : NULL;
  if (hovered == frame->mode_line_hover &&
      (!span || span->start == frame->mode_line_hover_start))
    return;
  bool explained = frame->mode_line_hover != NULL;
  frame->mode_line_hover = hovered;
  frame->mode_line_hover_start = span ? span->start : 0;
  if (frame->wm.minibuffer_active)
    return;

  Lisp help = span && span->help_echo ? lisp_own(span->help_echo) : NULL;
  if (help && lisp_is_symbol(help)) { // A function computing the text
    Buffer *saved = current_buffer;
    size_t point = window->buffer->pt;
    current_buffer = window->buffer;
    Lisp function = lisp_lookup(lisp_symbol_name(help), NULL), text = NULL;
    if (lisp_is_procedure(function))
      free(lisp_call_protected(function, 0, NULL, &text));
    current_buffer = saved;
    window->buffer->pt = point;
    lisp_drop(&function);
    lisp_drop(&help);
    help = text;
  }
  if (help && lisp_is_string(help)) {
    char line[1024]; // The echo area shows the lines as one, like Emacs
    size_t length = 0;
    for (const char *c = lisp_c_string(help); *c && length + 3 < sizeof(line);
         c++) {
      if (*c == '\n')
        line[length++] = ',';
      line[length++] = *c == '\n' ? ' ' : *c;
    }
    line[length] = '\0';
    message("%s", line);
  } else if (explained)
    message("");
  lisp_drop(&help);
}

// Returns true if the position is on a window divider
static bool is_on_divider(float x, float y, Window *win, Window **out_parent) {
  if (!win || is_leaf_window(win))
    return false;

  if (win->split_type == SPLIT_VERTICAL) {
    float divider_x = win->x + win->width * win->split_ratio;
    float divider_width =
        1.0f; // TODO Once window dividers width is customizable
              // change this to use the customized one

    // Check if mouse is within divider bounds
    if (x >= divider_x - divider_width / 2 &&
        x <= divider_x + divider_width / 2 && y >= win->y &&
        y <= win->y + win->height) {
      if (out_parent)
        *out_parent = win;
      return true;
    }
  }

  // Recursively check children
  if (is_on_divider(x, y, win->left, out_parent))
    return true;
  if (is_on_divider(x, y, win->right, out_parent))
    return true;

  return false;
}

static bool is_on_draggable_modeline(float x, float y, Window *win,
                                     Window **out_parent) {
  if (!win)
    return false;

  // If it's a leaf window with a modeline
  if (is_leaf_window(win) && !win->is_minibuffer &&
      modeline_format_visible(win->buffer)) {
    Font *font = get_face_font(get_face(FACE_DEFAULT));
    float line_height = font->ascent + font->descent;
    float modeline_y = win->y;

    // Check if mouse is on this window's modeline
    if (x >= win->x && x <= win->x + win->width && y >= modeline_y &&
        y <= modeline_y + line_height) {

      // Now check if this window has a horizontal split parent with this window
      // on top We need to traverse up to find the parent For now, we'll check
      // in the parent finding logic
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
    if (found)
      return true;
  }
  if (win->right) {
    found = is_on_draggable_modeline(x, y, win->right, out_parent);
    if (found)
      return true;
  }

  return false;
}

// Check if 'target' is a descendant of 'node' (or is the node itself)
static bool is_descendant_of(Window *node, Window *target) {
  if (!node)
    return false;
  if (node == target)
    return true;

  if (is_leaf_window(node))
    return false;

  return is_descendant_of(node->left, target) ||
         is_descendant_of(node->right, target);
}

// Find the horizontal split parent where this window is in the top child
// subtree
static Window *find_horizontal_split_parent(Window *root, Window *target) {
  if (!root || is_leaf_window(root))
    return NULL;

  // Search children first so nested C-x 2 layouts select the nearest
  // horizontal ancestor. Checking root first would make a modeline in the
  // top pane of an inner split resize the outer split below it.
  Window *result = find_horizontal_split_parent(root->left, target);
  if (result)
    return result;
  result = find_horizontal_split_parent(root->right, target);
  if (result)
    return result;

  // This is the nearest matching parent only after no deeper split owns the
  // target. The modeline is draggable only for a top/left child.
  if (root->split_type == SPLIT_HORIZONTAL &&
      is_descendant_of(root->left, target)) {
    return root;
  }
  return NULL;
}

// Store absolute positions of all dividers when drag starts
typedef struct {
  Window *window;
  float absolute_position; // Absolute X or Y position
} DividerPosition;

static DividerPosition saved_dividers[64];
static int saved_divider_count = 0;

static bool is_dragging_divider = false;
static bool is_dragging_modeline = false;
static bool is_dragging_selection = false;
static Window *dragging_selection_window = NULL;
static size_t dragging_selection_anchor = 0;
static double selection_drag_callback_total_ms;
static double selection_drag_callback_max_ms;
static double selection_drag_hover_total_ms;
static double selection_drag_extend_total_ms;
static double selection_drag_hook_total_ms;
static double selection_drag_other_total_ms;
static size_t selection_drag_callback_count;
static double selection_drag_render_total_ms;
static double selection_drag_render_max_ms;
static size_t selection_drag_render_count;
static Window *dragging_divider_parent = NULL;
static Window *dragging_modeline_window = NULL;
static Window *dragging_modeline_parent = NULL;

static float drag_start_x = 0;
static float drag_start_y = 0;
static float drag_start_ratio = 0;

static double monotonic_seconds(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (double)now.tv_sec + (double)now.tv_nsec / 1000000000.0;
}

static void save_divider_positions(Window *win, bool vertical,
                                   Window *exclude) {
  if (!win || is_leaf_window(win))
    return;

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

// Check if a window's children would all meet minimum size requirements with
// given ratio
static bool check_min_sizes_recursive(Window *win, bool is_vertical) {
  if (!win || is_leaf_window(win))
    return true;

  // Get minimum sizes from Scheme functions
  float min_width_pixels =
      lisp_to_double(lisp_window_min_pixel_width(LISP_UNDEFINED));
  float min_height_pixels =
      lisp_to_double(lisp_window_min_pixel_height(LISP_UNDEFINED));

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
  if (!check_min_sizes_recursive(win->left, is_vertical))
    return false;
  if (!check_min_sizes_recursive(win->right, is_vertical))
    return false;

  return true;
}

// Restore divider positions, but allow them to move if constrained
// Returns true if all dividers were successfully restored without violating min
// size
static bool restore_divider_positions() {
  // Get minimum sizes from Scheme functions
  float min_width_pixels =
      lisp_to_double(lisp_window_min_pixel_width(LISP_UNDEFINED));
  float min_height_pixels =
      lisp_to_double(lisp_window_min_pixel_height(LISP_UNDEFINED));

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

static void handle_mouse_button(int button, int action, int mods) {
  (void)mods;
  if ((button == MOUSE_BUTTON_MIDDLE || button == MOUSE_BUTTON_RIGHT) &&
      action == RELEASE) {
    Frame *frame = event_frame();
    if (!frame)
      return;
    double pointer_x, pointer_y;
    getCursorPos(obs_window_glfw(obs_current_event_window()), &pointer_x,
                 &pointer_y);
    if (frame != selected_frame)
      select_frame(frame);
    Window *window = mode_line_window_at(
        (float)pointer_x, (float)frame->height - (float)pointer_y);
    if (window)
      click_mode_line(window, (float)pointer_x, button);
    return;
  }
  if (button == MOUSE_BUTTON_LEFT) {
    GLFWwindow *ew = obs_window_glfw(obs_current_event_window());
    Frame *ef = event_frame();
    if (!ef)
      return;
    if (ef != selected_frame)
      select_frame(ef); // click-to-select frames

    double xpos, ypos;
    getCursorPos(ew, &xpos, &ypos);

    float x = (float)xpos;
    float y = (float)ef->height - (float)ypos;

    if (action == PRESS && popup_mouse(x, y, "click"))
      return;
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
        save_divider_positions(selected_frame->wm.root, is_vertical,
                               divider_parent);

        return;
      }

      // Check if clicking on a draggable modeline - set up drag but don't
      // switch window yet
      Window *modeline_window = NULL;
      if (is_on_draggable_modeline(x, y, selected_frame->wm.root,
                                   &modeline_window)) {
        // Find the horizontal split parent
        Window *h_parent = find_horizontal_split_parent(selected_frame->wm.root,
                                                        modeline_window);
        if (h_parent) {
          // Start dragging the modeline
          is_dragging_modeline = true;
          dragging_modeline_window = modeline_window;
          dragging_modeline_parent = h_parent;
          drag_start_x = x;
          if (lisp_get_bool("window-resize-pixelwise", false)) {
            drag_start_y = y;
          } else {
            Font *font = get_face_font(get_face(FACE_DEFAULT));
            drag_start_y = modeline_window->y + font->ascent + font->descent;
          }
          drag_start_ratio = h_parent->split_ratio;

          // Save all other horizontal divider positions
          saved_divider_count = 0;
          save_divider_positions(selected_frame->wm.root, false,
                                 h_parent); // false = horizontal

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

        if (clicked_on_modeline && modeline_format_visible(clicked_window->buffer)) {
          click_mode_line(clicked_window, x, button);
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

        if (textprop_activate_button(clicked_window->buffer,
                                     clicked_window->buffer->pt)) {
          lisp_note_activity();
          run_hook("post-command-hook");
          return;
        }

        if (clicked_window->is_minibuffer &&
            lisp_get_bool("vertico-mouse-mode--enabled", false) &&
            minibuffer_vertico_mouse_select_at_point()) {
          minibuffer_complete_and_exit();
          lisp_note_activity();
          run_hook("post-command-hook");
          return;
        }

        // Which-Key descriptions carry a canonical command name. Resolve and
        // invoke it after restoring the source window, just like completing
        // the corresponding key sequence.
        if (which_key_run_command_at(clicked_window->buffer,
                                            clicked_window->buffer->pt)) {
          lisp_note_activity();
          run_hook("post-command-hook");
          return;
        }

        double click_time = monotonic_seconds();
        if (paren_handle_delimiter_click(clicked_window->buffer,
                                         clicked_window->buffer->pt,
                                         click_time)) {
          clicked_window->point = clicked_window->buffer->pt;
          clicked_window->buffer->cursor.selection_dragging = false;
          is_dragging_selection = false;
          dragging_selection_window = NULL;
          reset_cursor_blink(clicked_window->buffer);
          lisp_note_activity();
          run_hook("post-command-hook");
          return;
        }

        dragging_selection_window = clicked_window;
        dragging_selection_anchor = clicked_window->buffer->pt;
        is_dragging_selection = true;
        clicked_window->buffer->cursor.selection_dragging = true;
        reset_cursor_blink(clicked_window->buffer);
        if (getenv("GLEMAX_PROFILE_MOUSE_DRAG"))
          fprintf(stderr, "mouse-drag started at %zu\n",
                  clicked_window->buffer->pt);

        // A mouse click is an editor command for idle-timer purposes.
        // Run the same post-command path as keyboard movement so Show
        // Paren updates after the click has settled.
        lisp_note_activity();
        run_hook("post-command-hook");
      }
    } else if (action == RELEASE) {
      if (is_dragging_selection) {
        if (dragging_selection_window &&
            dragging_selection_window->buffer == current_buffer &&
            current_buffer->pt != dragging_selection_anchor) {
          current_buffer->region.mark = (ssize_t)dragging_selection_anchor;
          current_buffer->region.active = true;
        } else if (dragging_selection_window) {
          dragging_selection_window->buffer->region.active = false;
        }
        is_dragging_selection = false;
        if (dragging_selection_window && dragging_selection_window->buffer)
          dragging_selection_window->buffer->cursor.selection_dragging = false;
        dragging_selection_window = NULL;
        if (getenv("GLEMAX_PROFILE_MOUSE_DRAG") &&
            selection_drag_callback_count > 0) {
          fprintf(stderr, "mouse-drag callbacks=%zu avg_ms=%.3f max_ms=%.3f\n",
                  selection_drag_callback_count,
                  selection_drag_callback_total_ms /
                      (double)selection_drag_callback_count,
                  selection_drag_callback_max_ms);
          fprintf(stderr,
                  "mouse-drag phase_avg_ms hover=%.3f extend=%.3f "
                  "post_command_hooks=%.3f other=%.3f\n",
                  selection_drag_hover_total_ms /
                      (double)selection_drag_callback_count,
                  selection_drag_extend_total_ms /
                      (double)selection_drag_callback_count,
                  selection_drag_hook_total_ms /
                      (double)selection_drag_callback_count,
                  selection_drag_other_total_ms /
                      (double)selection_drag_callback_count);
          if (selection_drag_render_count > 0)
            fprintf(stderr,
                    "mouse-drag wm_draw_frames=%zu avg_ms=%.3f max_ms=%.3f\n",
                    selection_drag_render_count,
                    selection_drag_render_total_ms /
                        (double)selection_drag_render_count,
                    selection_drag_render_max_ms);
          selection_drag_callback_total_ms = 0.0;
          selection_drag_callback_max_ms = 0.0;
          selection_drag_hover_total_ms = 0.0;
          selection_drag_extend_total_ms = 0.0;
          selection_drag_hook_total_ms = 0.0;
          selection_drag_other_total_ms = 0.0;
          selection_drag_callback_count = 0;
          selection_drag_render_total_ms = 0.0;
          selection_drag_render_max_ms = 0.0;
          selection_drag_render_count = 0;
        }
        if (getenv("GLEMAX_PROFILE_MOUSE_DRAG"))
          fprintf(stderr, "mouse-drag result point=%zu mark=%zd active=%d\n",
                  current_buffer->pt, current_buffer->region.mark,
                  current_buffer->region.active ? 1 : 0);
        lisp_note_activity();
        run_hook("post-command-hook");
      }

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

          if (released_window == dragging_modeline_window)
            click_mode_line(released_window, x, button);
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

static void handle_scroll(double xoffset, double yoffset) {
  TRACE_SCOPE(TRACE_MOUSE_WHEEL);
  (void)xoffset;
  // Get mouse position
  Frame *ef = event_frame();
  if (!ef)
    return;
  if (ef != selected_frame)
    select_frame(ef);

  double xpos, ypos;
  getCursorPos(obs_window_glfw(obs_current_event_window()), &xpos, &ypos);

  // Convert to screen coordinates
  float x = (float)xpos;
  float y = (float)ef->height - (float)ypos;

  if (popup_mouse(x, y, yoffset > 0 ? "up" : "down"))
    return;

  // Find window at this position
  Window *scroll_window = window_at_pos(x, y);

  if (!scroll_window)
    return;

  // Save current selection state
  Window *original_selected = selected_frame->wm.selected;
  Buffer *original_buffer = current_buffer;
  size_t original_point = current_buffer->pt;

  // Temporarily switch to the window under the mouse
  selected_frame->wm.selected = scroll_window;
  current_buffer = scroll_window->buffer;
  current_buffer->pt = scroll_window->point;

  bool control_down =
      isKeyDown(KEY_LEFT_CONTROL) || isKeyDown(KEY_RIGHT_CONTROL);
  bool alt_down = isKeyDown(KEY_LEFT_ALT) || isKeyDown(KEY_RIGHT_ALT);
  if (control_down) {
    lisp_c_define(
        "last-command-event",
        lisp_from_locale_string(
            alt_down ? (yoffset > 0 ? "C-M-<wheel-up>" : "C-M-<wheel-down>")
                     : (yoffset > 0 ? "C-<wheel-up>" : "C-<wheel-down>")));
    Lisp command = lisp_c_lookup(alt_down ? "mouse-wheel-global-text-scale"
                                          : "mouse-wheel-text-scale");
    if (lisp_is_true(lisp_variable_bound_p(command)) &&
        lisp_is_true(lisp_procedure_p(lisp_variable_ref(command)))) {
      lisp_call_1(lisp_variable_ref(command),
                  lisp_from_int(yoffset > 0 ? 1 : -1));
    }
    if (scroll_window != original_selected) {
      scroll_window->point = current_buffer->pt;
      selected_frame->wm.selected = original_selected;
      current_buffer = original_buffer;
      current_buffer->pt = original_point;
    }
    reset_cursor_blink(current_buffer);
    return;
  }

  int lines_to_scroll =
      mouse_wheel_take_lines(&scroll_window->wheel_scroll_remainder, yoffset);
  if (lines_to_scroll == 0)
    return;

  // One GLFW wheel unit scrolls two lines; fractional touchpad events are
  // accumulated independently per window by mouse_wheel_take_lines.
  PrefixArg saved = prefix_arg();
  set_prefix_arg(abs(lines_to_scroll));

  // Scroll based on direction
  if (lines_to_scroll > 0) {
    // Scroll down (content moves down, window view moves up)
    scroll_down_command();
  } else {
    // Scroll up (content moves up, window view moves down)
    scroll_up_command();
  }

  prefix_arg_set(saved);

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
static float snap_delta_to_char_width(float delta, float char_width,
                                      bool moving_positive) {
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
static void handle_cursor_pos(double xpos, double ypos) {
  bool profile_selection_drag =
      is_dragging_selection && getenv("GLEMAX_PROFILE_MOUSE_DRAG");
  double drag_callback_start =
      profile_selection_drag ? monotonic_seconds() : 0.0;
  double drag_phase_start = drag_callback_start;
  double xoffset = xpos - lastX;
  double yoffset = lastY - ypos;
  (void)xoffset;
  (void)yoffset;

  // Only show if pointer is currently hidden
  if (!lisp_get_bool("pointer-visible", true)) {
    showCursor();
    lisp_c_define("pointer-visible", LISP_T);
  }

  Frame *ef = event_frame();
  if (!ef)
    return;
  float x = (float)xpos;
  float y = (float)ef->height - (float)ypos;
  renderer2D_set_pointer_position(x, y);

  Window *hover_window = window_at_pos(x, y);
  bool content = hover_window && !hover_window->is_minibuffer &&
                 y >= hover_window->y + ef->line_height;
  bool map_drag_point =
      is_dragging_selection && hover_window && !hover_window->is_minibuffer;
  size_t hover_position =
      (content || map_drag_point) ? point_at_window_pos(hover_window, x, y) : 0;
  for (Buffer *buffer = all_buffers; buffer;) {
    bool inside = content && hover_window->buffer == buffer;
    bool changed =
        textprop_set_mouse_face(buffer, inside ? hover_position : 0, inside);
    if (changed && inside && buffer->props.hover_valid) {
      Lisp key = lisp_from_utf8_symbol("help-echo");
      Lisp help = get_text_property(buffer, hover_position, key);
      lisp_drop(&key);
      if (lisp_is_string(help))
        message("%s", lisp_c_string(help));
    }
    buffer = buffer->next;
    if (buffer == all_buffers)
      break;
  }
  if (profile_selection_drag) {
    double now = monotonic_seconds();
    selection_drag_hover_total_ms += (now - drag_phase_start) * 1000.0;
    drag_phase_start = now;
  }

  if (!is_dragging_selection && !is_dragging_modeline && !is_dragging_divider)
    hover_mode_line(x, y);

  // A normal left-button drag extends the region from the press anchor to
  // the character under the pointer.  Keep this separate from divider and
  // modeline dragging, which must never alter buffer selection.
  /* The GLFW button callback owns drag state.  Do not query
   * isMouseButtonDown here: Obsidian updates that polling state once per
   * frame, while cursor callbacks are delivered from the event queue. */
  if (is_dragging_selection && dragging_selection_window) {
    Window *drag_window = hover_window;
    if (drag_window &&
        drag_window->buffer == dragging_selection_window->buffer) {
      if (drag_window != selected_frame->wm.selected) {
        selected_frame->wm.selected->point = current_buffer->pt;
        selected_frame->wm.selected->is_selected = false;
        drag_window->is_selected = true;
        selected_frame->wm.selected = drag_window;
      }
      current_buffer = drag_window->buffer;
      size_t new_point = hover_position;
      set_point(new_point);
      drag_window->point = new_point;
      update_goal_column();
      current_buffer->region.mark = (ssize_t)dragging_selection_anchor;
      current_buffer->region.active = new_point != dragging_selection_anchor;
      current_buffer->cursor.selection_dragging = true;
      reset_cursor_blink(current_buffer);
      lisp_note_activity();
      if (profile_selection_drag) {
        double now = monotonic_seconds();
        selection_drag_extend_total_ms += (now - drag_phase_start) * 1000.0;
        drag_phase_start = now;
      }
      run_hook("post-command-hook");
      if (profile_selection_drag) {
        double now = monotonic_seconds();
        selection_drag_hook_total_ms += (now - drag_phase_start) * 1000.0;
        drag_phase_start = now;
      }
    }
  }

  // Handle divider dragging
  if (is_dragging_divider && dragging_divider_parent) {
    bool is_vertical = (dragging_divider_parent->split_type == SPLIT_VERTICAL);
    bool pixelwise = lisp_get_bool("window-resize-pixelwise", false);

    if (is_vertical) {
      // Vertical split - handle horizontal dragging
      float delta_x = x - drag_start_x;

      // Apply character-wise snapping to the delta, not the position
      if (!pixelwise) {
        float char_width = frame_char_width(selected_frame);
        bool moving_right = delta_x > 0;
        delta_x = snap_delta_to_char_width(delta_x, char_width, moving_right);
      }

      float new_position =
          drag_start_ratio * dragging_divider_parent->width + delta_x;
      float new_ratio = new_position / dragging_divider_parent->width;

      // Get minimum width in pixels
      float min_width =
          lisp_to_double(lisp_window_min_pixel_width(LISP_UNDEFINED));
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

      float new_position =
          drag_start_ratio * dragging_divider_parent->height + delta_y;
      float new_ratio = new_position / dragging_divider_parent->height;

      // Get minimum height in pixels
      float min_height =
          lisp_to_double(lisp_window_min_pixel_height(LISP_UNDEFINED));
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
    bool pixelwise = lisp_get_bool("window-resize-pixelwise", false);

    // Horizontal split - handle vertical dragging.  In line-wise mode the
    // saved origin is the modeline's top edge.
    float delta_y;
    if (pixelwise) {
      delta_y = y - drag_start_y;
    } else {
      Font *font = get_face_font(get_face(FACE_DEFAULT));
      float line_height = font->ascent + font->descent;
      delta_y = modeline_drag_line_delta(y, drag_start_y, line_height);
    }

    float new_position =
        drag_start_ratio * dragging_modeline_parent->height + delta_y;
    float new_ratio = new_position / dragging_modeline_parent->height;

    // Get minimum height in pixels
    float min_height =
        lisp_to_double(lisp_window_min_pixel_height(LISP_UNDEFINED));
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
    if (!check_min_sizes_recursive(selected_frame->wm.root,
                                   false)) { // false = horizontal
      // Revert - minimum size violated
      dragging_modeline_parent->split_ratio = old_ratio;
      wm_recalculate_layout();
      restore_divider_positions();
      wm_recalculate_layout();
    }
    update_windows_scroll();
  } else {
    // Not dragging - update cursor based on hover position
    Window *divider_parent = NULL;
    Window *modeline_window = NULL;
    GLFWcursor *desired_cursor = arrow_cursor;

    // Check vertical dividers first (higher priority)
    if (is_on_divider(x, y, selected_frame->wm.root, &divider_parent)) {
      desired_cursor = hresize_cursor;
    }
    // Then check draggable modelines
    else if (is_on_draggable_modeline(x, y, selected_frame->wm.root,
                                      &modeline_window)) {
      Window *h_parent = find_horizontal_split_parent(selected_frame->wm.root,
                                                      modeline_window);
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

  if (profile_selection_drag && is_dragging_selection) {
    double now = monotonic_seconds();
    double elapsed_ms = (now - drag_callback_start) * 1000.0;
    selection_drag_callback_total_ms += elapsed_ms;
    selection_drag_other_total_ms += (now - drag_phase_start) * 1000.0;
    if (elapsed_ms > selection_drag_callback_max_ms)
      selection_drag_callback_max_ms = elapsed_ms;
    selection_drag_callback_count++;
  }

  lastX = xpos;
  lastY = ypos;
}

static void window_resize_callback(int width, int height) {
  // Route to the frame whose OS window was resized (this may not be the
  // selected frame).
  Frame *f = event_frame();
  if (!f)
    f = selected_frame;

  if (f == selected_frame && (f->width != width || f->height != height))
    which_key_hide();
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

  f->resized = true; // Point must stay in sight; see `settle_resized_frame'
  bool inhibit_cursor_blink_on_frame_resize =
      lisp_get_bool("inhibit-cursor-blink-on-frame-resize", true);
  if (inhibit_cursor_blink_on_frame_resize)
    reset_cursor_blink(current_buffer);

  frame_resized_since_last_complete = true;

  /* printf("Width: %i, Height: %i\n", width, height); */
}

static void window_focus_callback(int focused) {
  Frame *ef = event_frame();
  if (!ef)
    ef = selected_frame;

  if (focused) {
    ef->focused = true;
    // Keyboard input follows OS focus: make the focused frame the
    // selected one, like Emacs does.
    if (ef != selected_frame)
      select_frame(ef);
  } else {
    ef->focused = false;
    renderer2D_set_pointer_position(-1.0f, -1.0f);
  }
}

// NOTE This won’t work on Wayland (Future of Desktop btw)
static void window_pos_callback(int xpos, int ypos) {
  Frame *f = event_frame();
  if (!f)
    f = selected_frame;
  f->x = xpos;
  f->y = ypos;
  printf("Frame position: %i %i\n", xpos, ypos);
}

// ── Command line ─────────────────────────────────────────────────────────────
// Two personalities:
//
//   * GUI (default): -e/--eval expressions are collected and run right after
//     startup, as always.  Other options keep their historical behavior of
//     being handed to Monad.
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
  OP_ARGV,    // argument following --script FILE; part of (argv), not executed
  OP_UNKNOWN, // unknown option; signalled in the pipeline, Emacs-style
} OpKind;

typedef struct {
  OpKind kind;
  const char *arg;
} BatchOp;

#define MAX_BATCH_OPS 1024
static BatchOp batch_ops[MAX_BATCH_OPS];
static int batch_op_count = 0;

static void add_op(OpKind kind, const char *arg) {
  if (batch_op_count < MAX_BATCH_OPS)
    batch_ops[batch_op_count++] = (BatchOp){kind, arg};
}

static bool opt_batch = false;
static bool opt_dump_image = false;
static const char *opt_dump_image_file = NULL;
static bool opt_no_init_file = false;
static bool opt_profile = false;
static const char *opt_profile_file = NULL;
static int g_argc;
static char **g_argv;

typedef struct {
  bool print_evals; // GUI startup evals print their value (historical);
                    // batch evals are silent, like Emacs --eval.
  bool stop;        // set by --kill / (kill-emacs)
} OpContext;

static void print_usage(const char *prog) {
  printf("Usage: %s [options] [file...]\n", prog);
  printf("\n");
  printf(
      "Batch mode (--batch or --script): no display, no GPU, stdout belongs\n");
  printf("to the script.  Options are processed left to right.\n");
  printf("\n");
  printf("  -e, --eval EXPR        evaluate EXPR after startup; repeatable\n");
  printf("      --eval=EXPR        same as --eval EXPR\n");
  printf("  -l, --load FILE        load FILE; relative names search the -L "
         "path\n");
  printf("  -f, --funcall FUNC     call FUNC as a command\n");
  printf("      --insert FILE      insert FILE contents at point\n");
  printf("      --visit FILE       visit FILE (same as a positional file)\n");
  printf("  -L, --directory DIR    prepend DIR to the load path\n");
  printf("      --kill             stop processing options and exit\n");
  printf("      --batch            run the batch pipeline and exit\n");
  printf("      --dump-image[=FILE]\n");
  printf("                         bake the Lisp libraries and the init file "
         "into the\n");
  printf("                         startup image (default: beside the "
         "executable)\n");
  printf("      --profile[=FILE]   profile the whole process; write on exit "
         "(default: glemax-profile.trace)\n");
  printf("      --script FILE      like --batch; run FILE and pass the "
         "remaining\n");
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

// Consume our options, writing the argv that Monad should see to `out` (which
// must have room for argc + 1 entries) and returning its new length.  In batch
// mode Monad gets only argv[0]; every remaining argument becomes an op.
static int parse_command_line(int argc, char **argv, char **out) {
  int n = 0;
  out[n++] = argv[0];
  bool script_args = false; // after --script FILE everything is script argv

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
    } else if (!strcmp(arg, "--dump-image")) {
      opt_batch = opt_dump_image = true;
    } else if (!strncmp(arg, "--dump-image=", 13)) {
      opt_batch = opt_dump_image = true;
      opt_dump_image_file = arg + 13;
    } else if (!strcmp(arg, "--profile")) {
      opt_profile = true;
    } else if (!strncmp(arg, "--profile=", 10)) {
      opt_profile = true;
      opt_profile_file = arg + 10;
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
               !strcmp(arg, "-Q") || !strcmp(arg, "--quick")) {
      opt_no_init_file = true;
    } else if (!strcmp(arg, "--no-site-file") || !strcmp(arg, "--no-splash") ||
               !strcmp(arg, "--no-x-resources") || !strcmp(arg, "-nw") ||
               !strcmp(arg, "--no-window-system") ||
               !strcmp(arg, "--terminal")) {
      // Accepted and implied: batch never loads an init file and never
      // opens a display, and the GUI has no splash or site init either.
    } else if (!strcmp(arg, "-h") || !strcmp(arg, "--help")) {
      print_usage(argv[0]);
      exit(0);
    } else if (!strcmp(arg, "--version")) {
      printf("glemax 0.1\n");
      exit(0);
    } else if (arg[0] == '-') {
      add_op(OP_UNKNOWN, arg);
    } else {
      add_op(OP_VISIT, arg);
    }
  }

  out[n] = NULL;
  return n;
}

// ── Batch pipeline ───────────────────────────────────────────────────────────

// Report an uncaught Scheme error the way Emacs batch does: "Error: <key>
// (<args>)" on stderr, exit status 255.  lisp_error (C subrs) throws
// (subr message fmt-args data); plain `error' throws (message . rest).  Reduce
// both to the message Emacs would show, wrapped as a one-element list.
static Lisp batch_error_handler(void *data, Lisp key, Lisp args) {
  (void)data;
  Lisp printable = args;

  // Emacs prints the formatted message wrapped in a one-element list:
  // Error: error ("boom").  Unrecognized throw shapes print the raw args.
  (void)args;
  char *msg = lisp_error_message();
  if (msg) {
    printable = lisp_list_1(lisp_from_locale_string(msg));
    free(msg);
  }

  Lisp port = lisp_open_output_string();
  lisp_display(lisp_from_locale_string("Error: "), port);
  lisp_display(key, port);
  lisp_display(lisp_from_locale_string(" "), port);
  lisp_write(printable, port);
  Lisp str = lisp_get_output_string(port);
  lisp_close_port(port);

  char *line = lisp_to_utf8_string(str);
  fprintf(stderr, "\n%s\n", line);
  free(line);
  fflush(stderr);
  exit(255);
  return LISP_UNSPECIFIED; // unreachable
}

static Lisp batch_ops_body(void *data) {
  OpContext *ctx = data;

  for (int i = 0; i < batch_op_count && !ctx->stop; i++) {
    BatchOp *op = &batch_ops[i];
    switch (op->kind) {
    case OP_EVAL:
      if (ctx->print_evals)
        lisp_eval_and_print(op->arg);
      else
        lisp_c_eval_string(op->arg);
      break;
    case OP_LOAD: {
      // Emacs -l tries the literal name first, then load-path.  Monad's
      // `load' only resolves relative to the cwd, so do the fallback
      // here against %load-path (which -L prepends to).
      Lisp path = LISP_NIL;
      if (op->arg[0] == '/' || access(op->arg, R_OK) == 0) {
        path = lisp_from_locale_string(op->arg);
      } else {
        Lisp lp = lisp_variable_ref(lisp_c_lookup("%load-path"));
        for (Lisp rest = lp; lisp_is_pair(rest) && lisp_is_false(path);
             rest = lisp_cdr(rest)) {
          char *dir = lisp_to_utf8_string(lisp_car(rest));
          size_t len = strlen(dir) + strlen(op->arg) + 2;
          char *full = malloc(len);
          if (full) {
            snprintf(full, len, "%s/%s", dir, op->arg);
            if (access(full, R_OK) == 0)
              path = lisp_from_utf8_string(full);
            free(full);
          }
          free(dir);
        }
        if (lisp_is_false(path))
          path = lisp_from_locale_string(op->arg); // let `load' report it
      }
      size_t failures = lisp_failed_load_count();
      lisp_call_1(lisp_variable_ref(lisp_c_lookup("load")), path);
      // An editor starts regardless; a batch job must report the failure.
      if (opt_batch && lisp_failed_load_count() != failures)
        lisp_misc_error("load", "Loading failed", LISP_NIL);
      break;
    }
    case OP_FUNCALL: {
      Lisp sym = lisp_from_locale_symbol(op->arg);
      Lisp var = lisp_module_variable(lisp_current_module(), sym);
      if (lisp_is_false(var) || lisp_is_false(lisp_variable_bound_p(var)))
        lisp_throw("void-function", lisp_list_1(sym));
      call_interactively(lisp_variable_ref(var));
      break;
    }
    case OP_INSERT: {
      size_t file_len = 0;
      char *buf = read_entire_file(op->arg, &file_len);
      if (!buf)
        lisp_error(lisp_from_utf8_symbol("file-missing"), "insert",
                   "Opening input file: No such file or directory, ~a",
                   lisp_list_1(lisp_from_locale_string(op->arg)), LISP_NIL);
      char *text = buf;
      buf[file_len] = '\0'; // read_entire_file already terminates
      lisp_call_1(lisp_variable_ref(lisp_c_lookup("insert")),
                  lisp_from_locale_string(text));
      free(buf);
      break;
    }
    case OP_VISIT:
      lisp_call_1(lisp_variable_ref(lisp_c_lookup("find-file")),
                  lisp_from_locale_string(op->arg));
      break;
    case OP_DIRECTORY: {
      Lisp var = lisp_c_lookup("%load-path");
      lisp_variable_set_x(var, lisp_cons(lisp_from_locale_string(op->arg),
                                         lisp_variable_ref(var)));
      break;
    }
    case OP_KILL:
      ctx->stop = true;
      should_quit = true;
      break;
    case OP_UNKNOWN: {
      Lisp msg = lisp_simple_format(
          LISP_NIL, lisp_from_utf8_string("Unknown option ‘~a’"),
          lisp_list_1(lisp_from_utf8_string(op->arg)));
      lisp_throw("error", lisp_list_1(msg));
      break;
    }
    case OP_ARGV:
      break; // consumed into (argv) by batch_main
    }
  }
  return LISP_UNSPECIFIED;
}

static void run_kill_glemax_hook(void) {
  run_hook("kill-emacs-hook");
  run_hook("kill-glemax-hook"); /* Its older name here */
}

// The headless startup path: same editor state as the GUI — buffers, faces,
// frame, window tree, Monad bindings — minus everything that needs a GPU, an
// X connection or an event loop.
static int batch_main(void) {
  // Normally done inside initWindow(): without it the first keymap binding
  // from lisp/ would dereference an empty KeyChordMap.
  keymap_init(&keymap);

  Buffer *scratch_buffer;
  Buffer *minibuf;
  Buffer *messages;
  {
    TRACE_SCOPE(TRACE_BATCH_BUFS);
    scratch_buffer = buffer_create("*scratch*");
    minibuf = buffer_create(" *Minibuf-0*");
    messages = buffer_create("*Messages*");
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
  Font *default_font = get_face_font(get_face(FACE_DEFAULT));
  float line_height = default_font->ascent + default_font->descent;
  float column_width = font_get_character(default_font, ' ')->ax;
  int width_px = (int)(80 * column_width) + 16; // + 8px fringe each side
  int height_px = (int)(25 * line_height);      // 24 text lines + minibuffer

  {
    TRACE_SCOPE(TRACE_BATCH_FRAME);
    selected_frame = create_frame(0, 0, width_px, height_px);
  }
  {
    TRACE_SCOPE(TRACE_BATCH_WM);
    wm_init(&selected_frame->wm, scratch_buffer, minibuf, 0, 0, width_px,
            height_px, line_height);
  }

  fringe_init();
  init_fringe_bindings();
  {
    TRACE_SCOPE(TRACE_BATCH_LISP);
    lisp_init();
    lisp_call_if_defined("process--startup", 0, NULL);
  }

  register_call_interactively(call_interactively_monad);
  register_call_interactively_named(call_interactively_monad_named);
  register_keychord_native_action_guard(lisp_run_native_command);
  lisp_install_default_keybindings();
  init_draw_cache();
  profile_draw_config_hotpath();

  init_text_input();
  init_function_keys();
  init_keystrokes();
  register_command_loop();
  if (getenv("GLEMAX_PROFILE_KEY_HOTPATH")) {
    key_hotpath_profile_start();
    keychord_reset_lookup_profile();
  }

  if (opt_dump_image) {
    bool written =
        glemax_monad_image_write(lisp_monad_image(), opt_dump_image_file);
    fflush(NULL);
    /* This session exists for its image.  Hooks and history files belong to
     * the sessions that will use it. */
    _exit(written ? 0 : 1);
  }

  // Emacs batch variables.
  lisp_c_define("noninteractive", LISP_T);
  Lisp cla = LISP_NIL;
  for (int i = g_argc - 1; i >= 0; i--)
    cla = lisp_cons(lisp_from_locale_string(g_argv[i]), cla);
  lisp_gc_protect_object(cla);
  lisp_c_define("command-line-args", cla);

  Lisp argv_list = LISP_NIL;
  for (int i = batch_op_count - 1; i >= 0; i--)
    if (batch_ops[i].kind == OP_ARGV)
      argv_list =
          lisp_cons(lisp_from_locale_string(batch_ops[i].arg), argv_list);
  lisp_gc_protect_object(argv_list);
  lisp_c_define("argv", argv_list);

  OpContext ctx = {.print_evals = false, .stop = false};
  run_hook("after-init-hook");
  {
    TRACE_SCOPE(TRACE_BATCH_OPS);
    lisp_c_catch(LISP_T, batch_ops_body, &ctx, batch_error_handler, NULL, NULL,
                 NULL);
  }

  if (key_hotpath_profile.enabled) {
    fprintf(
        stderr,
        "key-hotpath count=%" PRIu64 " before_ns=%" PRIu64 " after_ns=%" PRIu64
        " before_state=%" PRIu64 " before_event=%" PRIu64
        " before_hook=%" PRIu64 " before_pointer=%" PRIu64
        " command_ns=%" PRIu64 " after_view=%" PRIu64 " after_command=%" PRIu64
        " after_reset_blink=%" PRIu64 " after_scroll=%" PRIu64
        " after_prefix=%" PRIu64 " after_goal=%" PRIu64 " after_state=%" PRIu64
        " after_hook=%" PRIu64 "\n",
        key_hotpath_profile.count, key_hotpath_profile.before_ns,
        key_hotpath_profile.after_ns, key_hotpath_profile.before_state_ns,
        key_hotpath_profile.before_event_ns, key_hotpath_profile.before_hook_ns,
        key_hotpath_profile.before_pointer_ns, key_hotpath_profile.command_ns,
        key_hotpath_profile.after_view_ns, key_hotpath_profile.after_command_ns,
        key_hotpath_profile.after_reset_blink_ns,
        key_hotpath_profile.after_scroll_ns,
        key_hotpath_profile.after_prefix_ns, key_hotpath_profile.after_goal_ns,
        key_hotpath_profile.after_state_ns, key_hotpath_profile.after_hook_ns);
    fprintf(stderr, "key-hotpath image_binding_enumerations=%" PRIu64 "\n",
            glemax_monad_image_binding_enumeration_count());
    fprintf(stderr, "key-hotpath scroll_cache_fast_hits=%" PRIu64 "\n",
            wm_scroll_cache_fast_hits());
    fprintf(stderr, "key-hotpath scroll_visibility_fast_hits=%" PRIu64 "\n",
            wm_scroll_visibility_fast_hits());
    fprintf(stderr, "key-hotpath show_paren_fast_skips=%" PRIu64 "\n",
            show_paren_fast_skips());
    fprintf(stderr, "key-hotpath goal_cache_fast_updates=%" PRIu64 "\n",
            edit_goal_cache_fast_updates());
    fprintf(stderr, "key-hotpath newline_cache_fast_updates=%" PRIu64 "\n",
            newline_cache_fast_updates());
    fprintf(stderr, "key-hotpath post_self_insert_fast_skips=%" PRIu64 "\n",
            hooks_self_insert_skips());
    fprintf(stderr, "key-hotpath shader_insert_event_reuses=%" PRIu64 "\n",
            buffer_shader_insert_event_reuses());
    fprintf(stderr, "key-hotpath undo_record_pool_allocations=%" PRIu64 "\n",
            undo_record_pool_allocations());
    fprintf(stderr, "key-hotpath keychord_lookup_cache_hits=%" PRIu64 "\n",
            keychord_lookup_cache_hits());
    fprintf(stderr, "key-hotpath keychord_repeat_fast_hits=%" PRIu64 "\n",
            keychord_repeat_fast_hits());
    fprintf(stderr, "key-hotpath interactive_proc_fast_writes=%" PRIu64 "\n",
            lisp_interactive_proc_fast_writes());
    fprintf(stderr,
            "key-hotpath interactive_command_name_cache_hits=%" PRIu64 "\n",
            key_hotpath_profile.interactive_command_name_cache_hits);
    fprintf(stderr,
            "key-hotpath interactive_dispatch_name_cache_hits=%" PRIu64 "\n",
            lisp_interactive_dispatch_name_cache_hits());
  }

  run_kill_glemax_hook();

  destroy_frame(selected_frame);
  destroy_all_buffers();
  free_faces();
  trace_report();

  fflush(stdout);
  fflush(stderr);
  return should_quit ? batch_exit_code : 0;
}

/* Several sizes may arrive between two pictures; lines are broken only for the
 * last one. */
static void settle_resized_frame(Frame *f) {
  if (!f->resized)
    return;
  f->resized = false;
  update_windows_scroll();
}

bool glemax_render_frames_once(void) {
  Frame *head = frame_ring_head();
  if (!head)
    return false;

  double started = getTime();
  show_paren_native_tick();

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

  vertico_render_pending();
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
    } else if (f->message_expiry > 0.0) {
      redraw_at(f->message_expiry);
    }

    settle_resized_frame(f);
    frame_update_title(f);

    int profile_depth = glemax_profile_enter("redisplay_internal (C function)");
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
    bool profile_drag_render =
        is_dragging_selection && getenv("GLEMAX_PROFILE_MOUSE_DRAG");
    double drag_render_start = profile_drag_render ? monotonic_seconds() : 0.0;
    wm_draw(&selected_frame->wm);
    if (profile_drag_render) {
      double render_ms = (monotonic_seconds() - drag_render_start) * 1000.0;
      selection_drag_render_total_ms += render_ms;
      if (render_ms > selection_drag_render_max_ms)
        selection_drag_render_max_ms = render_ms;
      selection_drag_render_count++;
    }
    {
      TRACE_SCOPE(TRACE_END_FRAME);
      obs_end_frame(f->oswin);
    }
    glemax_profile_leave(profile_depth);
    /* A new size is taken once it has stopped changing. */
    if (f->oswin->framebufferResized || f->oswin->swapchainOutOfDate)
      redraw_soon();
    if (glemax_trace_enabled) {
      ObsFrameProfile profile = {0};
      obs_frame_profile_get(&profile);
      trace_engine_frame(&(TraceEngineFrame){
          .begin_fence_wait_ns = profile.begin_fence_wait_ns,
          .geometry_upload_ns = profile.geometry_upload_ns,
          .acquire_image_ns = profile.acquire_image_ns,
          .image_fence_wait_ns = profile.image_fence_wait_ns,
          .command_record_ns = profile.command_record_ns,
          .queue_submit_ns = profile.queue_submit_ns,
          .queue_present_ns = profile.queue_present_ns,
          .vertex2d_data_bytes = profile.vertex2d_data_bytes,
          .vertex2d_count = profile.vertex2d_count,
      });
    }
    trace_frame_done();

    f->wm.selected->point = current_buffer->pt;
    selected_frame = saved_frame;
    current_buffer = saved_buf;
    current_buffer->pt = saved_pt;
    obs_window_set_current(saved_oswin);
    f = f->next_frame;
  } while (f && f != head);
  modeline_note_frame(getTime() - started);
  return true;
}

/* Nothing catches an error above these: it would end the editor. */
typedef struct {
  int button, action, mods;
  double x, y;
} MouseEvent;

static void run_mouse_button(void *data) {
  const MouseEvent *event = data;
  handle_mouse_button(event->button, event->action, event->mods);
}

static void run_scroll(void *data) {
  const MouseEvent *event = data;
  handle_scroll(event->x, event->y);
}

static void run_cursor_pos(void *data) {
  const MouseEvent *event = data;
  handle_cursor_pos(event->x, event->y);
}

static void mouse_button_callback(int button, int action, int mods) {
  lisp_run_event(run_mouse_button,
                 &(MouseEvent){.button = button, .action = action, .mods = mods});
}

static void scroll_callback(double x, double y) {
  lisp_run_event(run_scroll, &(MouseEvent){.x = x, .y = y});
}

static void cursor_pos_callback(double x, double y) {
  lisp_run_event(run_cursor_pos, &(MouseEvent){.x = x, .y = y});
}

static void inner_main(void *data, int argc, char **argv) {
  (void)data;
  (void)argc;
  (void)argv;
  bool profile_startup = getenv("GLEMAX_PROFILE_STARTUP") != NULL;
  double startup_phase = profile_startup ? monotonic_seconds() : 0.0;

  /* Boot the persistent Monad image before any editor object can be
   * constructed.  Buffers, faces, and frames all carry object-space values
   * during initialization. */
  if (!lisp_core_is_booted())
    lisp_core_boot(batch_mode);
  if (profile_startup) {
    double now = monotonic_seconds();
    fprintf(stderr, "[startup] core-boot-total=%.3fms\n",
            (now - startup_phase) * 1000.0);
    startup_phase = now;
  }

  /* So that the debugger can tell how an error came about. */
  profiler_keep_call_stack(!batch_mode);

  if (batch_mode) {
    lisp_set_value(lisp_symbol("noninteractive"), lisp_own(LISP_T));
    // Headless: no window, no Vulkan, no X11, no cursor timers.  The
    // editor data model (buffers, faces, frame, windows, Monad) is built
    // exactly as in the GUI so scripts see the same editor.
    exit(batch_main());
  }

  obs_frame_profile_enable(glemax_trace_enabled);
  // Glemax supplies the editor; Obsidian supplies the window and renderer.
  // Set this before initWindow so the engine does not initialize its own
  // editor assets, input handlers, or draw path.
  obs_set_editor_enabled(false);
  obs_set_scene_on_demand(true);
  obs_resize_set_settle_seconds(0.0); // Text is laid out anew while resizing
  initWindow(sw, sh, "Glemax");
  if (profile_startup) {
    double now = monotonic_seconds();
    fprintf(stderr, "[startup] obsidian-init-window=%.3fms\n",
            (now - startup_phase) * 1000.0);
    startup_phase = now;
  }
  init_cursors();
  registerMouseButtonCallback(mouse_button_callback);
  registerCursorPosCallback(cursor_pos_callback);
  registerWindowResizeCallback(window_resize_callback);
  registerWindowFocusCallback(window_focus_callback);
  registerWindowPosCallback(window_pos_callback);
  registerScrollCallback(scroll_callback);
  register_command_loop();

  init_text_input();
  text_input_attach(obs_window_glfw(context.primary));
  init_function_keys();
  register_raw_key_interceptor(quoted_insert_interceptor);
  register_raw_key_interceptor(describe_key_interceptor);
  init_keystrokes();

  Buffer *scratch_buffer = buffer_create("*scratch*");
  Buffer *minibuf = buffer_create(" *Minibuf-0*");
  Buffer *messages = buffer_create("*Messages*");
  (void)messages;

  sh = context.drawExtent.height;
  sw = context.drawExtent.width;
  printf("sw: %u, sh: %u\n", sw, sh);

  // Create the one and only frame (for now)
  init_faces();
  selected_frame = create_frame(0, 0, (int)sw, (int)sh);
  selected_frame->oswin = context.primary;
  wm_init(&selected_frame->wm, scratch_buffer, minibuf, 0, 0, sw, sh,
          selected_frame->line_height);

  fringe_init();
  init_fringe_bindings();
  lisp_init(); // IMPORTANT After initializing the windowManager
  lisp_call_if_defined("process--startup", 0, NULL);
  if (getenv("GLEMAX_PROFILE_KEY_HOTPATH"))
    key_hotpath_profile_start();
  if (profile_startup) {
    double now = monotonic_seconds();
    fprintf(stderr, "[startup] editor-lisp-init=%.3fms\n",
            (now - startup_phase) * 1000.0);
    startup_phase = now;
  }

  // Register the function that will be used to execute procedures bound to keys
  register_call_interactively(call_interactively_monad);
  register_call_interactively_named(call_interactively_monad_named);
  lisp_install_default_keybindings();

  init_draw_cache();
  if (profile_startup)
    fprintf(stderr, "[startup] first-ui-ready=%.3fms\n",
            (monotonic_seconds() - startup_phase) * 1000.0);

  // Run the command-line ops now that every procedure is registered.  This
  // is the scripting entry point: `glemax -e '(insert "hi")'`.  GUI startup
  // evals keep printing their value, as they always have.
  run_hook("after-init-hook");
  {
    TRACE_SCOPE(TRACE_SETUP);
    OpContext ctx = {.print_evals = true, .stop = false};
    lisp_c_catch(LISP_T, batch_ops_body, &ctx, batch_error_handler, NULL, NULL,
                 NULL);
  }

  run_hook("emacs-startup-hook");
  run_hook("window-setup-hook");

  bool resize_pixelwise = lisp_get_bool("frame-resize-pixelwise", false);
  if (!resize_pixelwise && selected_frame->oswin) {
    obs_window_set_resize_increments(
        selected_frame->oswin, selected_frame->column_width,
        selected_frame->line_height,
        selected_frame->left_fringe_width + selected_frame->right_fringe_width +
            selected_frame->column_width,
        selected_frame->line_height);
  }

  event_loop_init();
  while (event_loop_step())
    ;

  // Run kill-glemax-hook before cleanup
  run_kill_glemax_hook();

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
  trace_report();
}

int main(int argc, char **argv) {
  // Strip our own options so Monad does not try to interpret them.
  char **filtered = calloc((size_t)argc + 1, sizeof *filtered);
  if (!filtered) {
    fprintf(stderr, "%s: out of memory\n", argv[0]);
    return 1;
  }
  int filtered_argc = parse_command_line(argc, argv, filtered);

  batch_mode = opt_batch;
  lisp_set_no_init_file(opt_no_init_file);
  if (opt_dump_image)
    lisp_core_record_image();
  g_argc = argc;
  g_argv = argv;
  configure_project_monad_cache();

  if (batch_mode) {
    // Hermeticity: Monad must not write bytecode caches (or print compile
    // chatter) on a CI machine.  Left alone when the user set it.
    setenv("MONAD_AUTO_COMPILE", "0", 0);
  }

  // UTF-8 process locale: lisp_from/to_locale_string otherwise run in the
  // C locale and substitute '?' for every non-ASCII byte (see undo-utf8).
  setlocale(LC_ALL, "");

  if (opt_profile) {
    setenv("GLEMAX_TRACE", "1", 1);
    if (opt_profile_file && *opt_profile_file) {
      setenv("GLEMAX_TRACE_FILE", opt_profile_file, 1);
    } else if (!getenv("GLEMAX_TRACE_FILE")) {
      setenv("GLEMAX_TRACE_FILE", "glemax-profile.trace", 0);
    }
  }
  trace_init();
  if (!batch_mode)
    install_terminal_interrupt_handler();

  inner_main(NULL, filtered_argc, filtered);
  return 0;
}
