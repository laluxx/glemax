#include "candidates.h"
#include "vertico.h"
#include "faces.h"
#include "frame.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "string_props.h"
#include "textprop.h"
#include "wm.h"
#include <ctype.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

static struct {
  Lisp renderer;
  Lisp row_function, column; // See `vertico_set_row_function'

  /* Results for INPUT.  Candidates omit the first BASE bytes of it. */
  char *input;
  size_t base;
  char **names;    // The same strings, for access by index
  Lisp *rows;      // The text of those that were shown, or NULL
  int64_t rows_column;
  int scroll;      // The first one that is visible
  int total;
  int index;
  bool allow_prompt; // The input itself may be selected
  bool locked;       // Keep the selected candidate when the input changes

  /* Text inserted into the minibuffer buffer, in characters. */
  size_t count_width;
  size_t rendered_start;
  bool rendered;
  bool pending; // To be rendered before the next frame
} vertico = {.index = -1};

/* ── Candidates ──────────────────────────────────────────────────────────── */

typedef struct Candidate {
  char *name;
  size_t length;
  int rank; // Position in the history, or INT_MAX
} Candidate;

typedef struct HistoryName {
  char *name;
  int rank;
} HistoryName;

static char *candidate_text(Lisp item) {
  if (lisp_is_string(item))
    return lisp_to_locale_string(item);
  return lisp_is_symbol(item) ? strdup(lisp_symbol_name(item)) : NULL;
}

/* Orderless is asked for in `completion-styles', as in Emacs. */
static bool orderless_style(void) {
  static Lisp variable, orderless;
  lisp_cached_symbol(&variable, "completion-styles");
  lisp_cached_symbol(&orderless, "orderless");
  Lisp styles = lisp_variable_ref(variable);
  bool found = lisp_is_pair(styles) &&
               lisp_is_true(lisp_memq(orderless, styles));
  lisp_drop(&styles);
  return found;
}

static int compare_history(const void *a, const void *b) {
  const HistoryName *x = a, *y = b;
  int order = strcmp(x->name, y->name);
  return order ? order : (x->rank > y->rank) - (x->rank < y->rank);
}

/* Names used before, sorted.  File names contribute their next component. */
static HistoryName *read_history(const char *input, size_t base,
                                 size_t *count) {
  const MinibufferCompletion *completion = minibuffer_completion();
  size_t capacity = 0;
  HistoryName *names = NULL;
  *count = 0;
  for (int rank = 0; completion->history; rank++) {
    char *name = get_history_element(completion->history, rank);
    if (!name)
      break;
    if (base) {
      if (strncmp(name, input, base) != 0) {
        free(name);
        continue;
      }
      char *slash = strchr(name + base, '/');
      if (slash)
        slash[1] = '\0';
      memmove(name, name + base, strlen(name + base) + 1);
    }
    if (*count == capacity) {
      capacity = capacity ? capacity * 2 : 64;
      HistoryName *grown = realloc(names, capacity * sizeof(*names));
      if (!grown) {
        free(name);
        break;
      }
      names = grown;
    }
    names[(*count)++] = (HistoryName){.name = name, .rank = rank};
  }
  if (names)
    qsort(names, *count, sizeof(*names), compare_history);
  return names;
}

static int history_rank(const HistoryName *names, size_t count,
                        const char *name) {
  size_t low = 0, high = count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (strcmp(names[middle].name, name) < 0)
      low = middle + 1;
    else
      high = middle;
  }
  return low < count && strcmp(names[low].name, name) == 0 ? names[low].rank
                                                          : INT_MAX;
}

/* By history, then length, then alphabetically. */
static int compare_candidates(const void *a, const void *b) {
  const Candidate *x = a, *y = b;
  if (x->rank != y->rank)
    return x->rank < y->rank ? -1 : 1;
  if (x->length != y->length)
    return x->length < y->length ? -1 : 1;
  return strcmp(x->name, y->name);
}

static void sort_candidates(Candidate *candidates, int total,
                            const char *input, size_t base) {
  static Lisp variable;
  lisp_cached_symbol(&variable, "vertico-sort-function");
  Lisp function = lisp_variable_ref(variable);
  bool sort = lisp_is_true(function);
  lisp_drop(&function);
  if (!sort)
    return;
  size_t history_count;
  HistoryName *history = read_history(input, base, &history_count);
  for (int i = 0; i < total; i++)
    candidates[i].rank =
        history_rank(history, history_count, candidates[i].name);
  qsort(candidates, (size_t)total, sizeof(*candidates), compare_candidates);
  for (size_t i = 0; i < history_count; i++)
    free(history[i].name);
  free(history);
}

/* What the table has for QUERY, sorted.  It is kept for the next keys: they
 * only choose from it. */
typedef struct Found {
  char *query;
  char **names;
  int count;
} Found;

static Found found_all, found_exactly;

static void forget_found(Found *found) {
  for (int i = 0; i < found->count; i++)
    free(found->names[i]);
  free(found->names);
  free(found->query);
  *found = (Found){0};
}

static void find(Found *found, const char *input, size_t length, size_t base) {
  if (found->query && strlen(found->query) == length &&
      memcmp(found->query, input, length) == 0)
    return;
  forget_found(found);
  found->query = strndup(input, length);
  Lisp matches = minibuffer_completion_matches(found->query);
  int capacity = (int)lisp_length(matches);
  Candidate *candidates =
      malloc(((size_t)capacity + 1) * sizeof(*candidates));
  found->names = malloc(((size_t)capacity + 1) * sizeof(char *));
  if (!candidates || !found->names)
    abort();
  for (Lisp tail = matches; lisp_is_pair(tail);
       tail = lisp_cdr_borrowed(tail)) {
    char *name = candidate_text(lisp_car_borrowed(tail));
    if (name)
      candidates[found->count++] =
          (Candidate){.name = name, .length = strlen(name), .rank = INT_MAX};
  }
  lisp_drop(&matches);
  sort_candidates(candidates, found->count, input, base);
  for (int i = 0; i < found->count; i++)
    found->names[i] = candidates[i].name;
  free(candidates);
}

/* Those of FOUND with the words of PATTERN; the strings stay its own. */
static char **choose(const Found *found, const char *pattern, int *total) {
  char **names = malloc(((size_t)found->count + 1) * sizeof(char *));
  if (!names)
    abort();
  *total = 0;
  for (int i = 0; i < found->count; i++)
    if (!*pattern || candidate_has_words(found->names[i], pattern))
      names[(*total)++] = found->names[i];
  return names;
}

static void move_to_front(char **names, int total, const char *name) {
  for (int i = 1; i < total; i++)
    if (strcmp(names[i], name) == 0) {
      char *found = names[i];
      memmove(names + 1, names, (size_t)i * sizeof(*names));
      names[0] = found;
      return;
    }
}

/* Whether INPUT may be entered. */
static bool input_is_valid(const char *input, char **names, int total) {
  return (total && !vertico.base && strcmp(names[0], input) == 0) ||
         minibuffer_completion_test(input);
}

static void forget_rows(void) {
  for (int i = 0; vertico.rows && i < vertico.total; i++)
    if (vertico.rows[i])
      lisp_drop(&vertico.rows[i]);
}

static void free_results(void) {
  forget_rows();
  free(vertico.rows);
  vertico.rows = NULL;
  free(vertico.names);
  free(vertico.input);
  vertico.names = NULL;
  vertico.input = NULL;
  vertico.total = 0;
}

static bool preselects(const char *policy) {
  static Lisp variable;
  lisp_cached_symbol(&variable, "vertico-preselect");
  Lisp value = lisp_variable_ref(variable);
  bool same =
      lisp_is_symbol(value) && strcmp(lisp_symbol_name(value), policy) == 0;
  lisp_drop(&value);
  return same;
}

static void update_candidates(void) {
  char *input = get_minibuffer_contents();
  if (!input)
    return;
  if (vertico.input && strcmp(vertico.input, input) == 0) {
    free(input);
    return;
  }

  const MinibufferCompletion *completion = minibuffer_completion();
  const char *slash = completion->directory ? strrchr(input, '/') : NULL;
  size_t base = slash ? (size_t)(slash - input) + 1 : 0;
  const char *field = input + base;

  char *selected = vertico.locked && vertico.index >= 0
                       ? strdup(vertico.names[vertico.index])
                       : NULL;
  bool prompt_locked = vertico.locked && vertico.index < 0;
  int total = 0;
  char **names = NULL;
  if (orderless_style()) {
    find(&found_all, input, base, base);
    names = choose(&found_all, field, &total);
  }
  if (!total) {
    free(names);
    find(&found_exactly, input, strlen(input), base);
    names = choose(&found_exactly, "", &total);
  }
  if (completion->initial && *completion->initial)
    move_to_front(names, total, completion->initial);
  if (*field) {
    size_t length = strlen(field);
    char *directory = completion->directory ? malloc(length + 2) : NULL;
    if (directory) {
      memcpy(directory, field, length);
      memcpy(directory + length, "/", 2);
      move_to_front(names, total, directory);
      free(directory);
    }
    move_to_front(names, total, field);
  }

  free_results();
  vertico.input = input;
  vertico.base = base;
  vertico.names = names;
  vertico.total = total;
  int locked = -1;
  for (int i = 0; selected && locked < 0 && i < total; i++)
    if (strcmp(selected, names[i]) == 0)
      locked = i;
  free(selected);

  bool valid = input_is_valid(input, names, total);
  bool prompt_first = preselects("prompt");
  vertico.allow_prompt =
      !preselects("no-prompt") &&
      (valid || prompt_first || !completion->requires_match);
  vertico.locked =
      locked >= 0 || (prompt_locked && vertico.allow_prompt);
  if (vertico.locked)
    vertico.index = locked;
  else if (!vertico.total || prompt_first ||
           (base && !*field && valid && preselects("directory")))
    vertico.index = -1;
  else
    vertico.index = 0;
}

/* ── Selection ───────────────────────────────────────────────────────────── */

bool vertico_active(void) {
  return vertico.renderer && selected_frame &&
         selected_frame->wm.minibuffer_active &&
         minibuffer_completion()->collection &&
         lisp_is_true(minibuffer_completion()->collection);
}

int vertico_index(void) {
  if (vertico_active())
    update_candidates();
  return vertico.index;
}

int vertico_total(void) {
  if (vertico_active())
    update_candidates();
  return vertico.total;
}

void vertico_goto(int index) {
  if (!vertico_active())
    return;
  update_candidates();
  int first = vertico.allow_prompt || !vertico.total ? -1 : 0;
  if (index >= vertico.total)
    index = vertico.total - 1;
  vertico.index = index < first ? first : index;
  vertico.locked = vertico.index >= 0 || vertico.allow_prompt;
}

static int modulo(int value, int divisor) {
  int rest = value % divisor;
  return rest < 0 ? rest + divisor : rest;
}

void vertico_next(int count) {
  int index = vertico_index() + count;
  if (lisp_get_bool("vertico-cycle", false)) {
    if (!vertico.total)
      index = -1;
    else if (vertico.allow_prompt)
      index = modulo(index + 1, vertico.total + 1) - 1;
    else
      index = modulo(index, vertico.total);
  }
  vertico_goto(index);
}

static char *input_with_candidate(int index) {
  if (index < 0 || index >= vertico.total)
    return NULL;
  size_t length = strlen(vertico.names[index]);
  char *text = malloc(vertico.base + length + 1);
  if (text) {
    memcpy(text, vertico.input, vertico.base);
    memcpy(text + vertico.base, vertico.names[index], length + 1);
  }
  return text;
}

char *vertico_candidate(void) { return input_with_candidate(vertico_index()); }

char *vertico_insertion(void) {
  int index = vertico_index();
  return input_with_candidate(index < 0 ? 0 : index);
}

/* ── Display ─────────────────────────────────────────────────────────────── */

static Buffer *minibuffer(void) {
  return selected_frame && selected_frame->wm.minibuffer_window
             ? selected_frame->wm.minibuffer_window->buffer
             : NULL;
}

static Lisp face_symbol(void) {
  static Lisp symbol;
  return lisp_cached_symbol(&symbol, "face");
}

size_t vertico_input_end(size_t buffer_length) {
  return vertico.rendered ? vertico.rendered_start : buffer_length;
}

bool minibuffer_shows_candidates(void) { return vertico.rendered; }

static void set_input_point(Buffer *buffer, size_t point) {
  buffer->pt = point;
  selected_frame->wm.minibuffer_window->point = point;
}

/* The text was changed without the functions that edit. */
static void forget_lines(Buffer *buffer) {
  newline_cache_invalidate(buffer);
  wrap_cache_invalidate(buffer);
}

void vertico_clear(void) {
  Buffer *buffer = minibuffer();
  if (!vertico.rendered || !buffer)
    return;
  size_t end = rope_char_length(buffer->rope);
  if (vertico.rendered_start < end) {
    remove_text_properties(buffer, vertico.rendered_start, end);
    buffer->rope = rope_delete_chars(buffer->rope, vertico.rendered_start,
                                     end - vertico.rendered_start);
    forget_lines(buffer);
  }
  vertico.rendered = false;
  if (buffer->pt > vertico.rendered_start)
    set_input_point(buffer, vertico.rendered_start);
}

void vertico_reset(void) {
  free_results();
  forget_found(&found_all);
  forget_found(&found_exactly);
  vertico.base = 0;
  vertico.index = -1;
  vertico.allow_prompt = vertico.locked = vertico.rendered = false;
  vertico.pending = false;
  vertico.count_width = vertico.rendered_start = 0;
  vertico.scroll = 0;
  if (minibuffer())
    buffer_set(lisp_from_locale_symbol("truncate-lines"), LISP_NIL,
               minibuffer());
}

/* Expand the %s and %-Ns directives of FORMAT with successive ARGUMENTS. */
static size_t format_strings(char *out, size_t capacity, const char *format,
                             const char *const *arguments) {
  size_t length = 0;
  for (const char *at = format; *at && length + 1 < capacity; at++) {
    char *after;
    long width = *at == '%' ? strtol(at + 1, &after, 10) : 0;
    if (*at != '%' || *after != 's' || labs(width) > 100) {
      out[length++] = *at;
      continue;
    }
    int written = snprintf(out + length, capacity - length, "%*s", (int)width,
                           *arguments ? *arguments++ : "");
    length += (size_t)written;
    if (length >= capacity)
      length = capacity - 1;
    at = after;
  }
  out[length] = '\0';
  return length;
}

/* The selection's position and the number of candidates, before the prompt. */
static void display_count(Buffer *buffer) {
  static Lisp variable;
  lisp_cached_symbol(&variable, "vertico-count-format");
  Lisp format = lisp_variable_ref(variable);
  char text[128] = "";
  size_t width = 0;
  if (lisp_is_pair(format)) {
    char *outer = candidate_text(lisp_car_borrowed(format));
    char *inner = candidate_text(lisp_cdr_borrowed(format));
    char position[16], total[16], count[64];
    snprintf(position, sizeof(position), "%d", vertico.index + 1);
    snprintf(total, sizeof(total), "%d", vertico.total);
    const char *selection = vertico.index >= 0     ? position
                            : vertico.allow_prompt ? "*"
                                                   : "!";
    format_strings(count, sizeof(count), inner ? inner : "%s/%s",
                   (const char *const[]){selection, total, NULL});
    width = format_strings(text, sizeof(text), outer ? outer : "%s ",
                           (const char *const[]){count, NULL});
    free(outer);
    free(inner);
  }
  lisp_drop(&format);

  /* Positions after the count shift with its width, so let it only grow. */
  while (width < vertico.count_width && width + 1 < sizeof(text)) {
    text[width++] = ' ';
    text[width] = '\0';
  }
  size_t old = vertico.count_width;
  buffer->rope = rope_delete_chars(buffer->rope, 0, old);
  buffer->rope = rope_insert_chars(buffer->rope, 0, text, width);
  if (width != old) {
    textprop_adjust_insert(buffer, 0, width - old);
    Lisp prompt = lisp_from_int(face_id_from_name("minibuffer-prompt"));
    put_text_property(buffer, 0, width, face_symbol(), prompt);
    put_text_property(buffer, 0, width, lisp_from_locale_symbol("read-only"),
                      LISP_T);
    put_text_property(buffer, 0, width, lisp_from_locale_symbol("field"),
                      LISP_T);
    set_input_point(buffer, buffer->pt + width - old);
    vertico.count_width = width;
  }
}

/* Show that the input itself is what RET would submit. */
static void display_prompt_selection(Buffer *buffer, size_t input_end) {
  Lisp current = lisp_from_int(face_id_from_name("vertico-current"));
  size_t start = input_end;
  static Lisp field;
  lisp_cached_symbol(&field, "field");
  while (start > 0 && !lisp_is_true(get_text_property(buffer, start - 1, field)))
    start--;
  textprop_remove_face(buffer, start, input_end, current);
  if (vertico.index < 0 && vertico.allow_prompt)
    textprop_add_face(buffer, start, input_end, current);
}

/* A row's line end carries the faces of its text, which lets a face with
 * :extend reach the edge of the window. */
static void style_line_ends(Buffer *buffer, size_t start) {
  size_t position = start;
  rope_iter_t iterator;
  rope_iter_init(&iterator, buffer->rope, start);
  uint32_t character;
  while (rope_iter_next_char(&iterator, &character)) {
    if (character == '\n' && position > start) {
      Lisp face = get_text_property(buffer, position - 1, face_symbol());
      if (lisp_is_true(face))
        put_text_property(buffer, position, position + 1, face_symbol(), face);
    }
    position++;
  }
  rope_iter_destroy(&iterator);
}

/* Call the renderer with (INPUT CANDIDATES INDEX TOTAL), the end of the
 * minibuffer being current. */
static void call_renderer(Buffer *buffer, size_t end) {
  Lisp input = lisp_from_locale_string(vertico.input);
  Lisp names = lisp_own(LISP_NIL);
  for (int i = vertico.total; i-- > 0;) {
    Lisp name = lisp_from_locale_string(vertico.names[i]);
    Lisp list = lisp_cons(name, names);
    lisp_drop(&name);
    lisp_drop(&names);
    names = list;
  }
  Lisp state =
      lisp_list_4(input, names, lisp_from_int(vertico.index),
                  lisp_from_int(vertico.total));
  lisp_drop(&input);
  lisp_drop(&names);
  Buffer *saved_buffer = current_buffer;
  size_t saved_point = buffer->pt;
  current_buffer = buffer;
  set_input_point(buffer, end);
  Lisp result = LISP_UNSPECIFIED;
  LISP_PROTECT(
      vertico_frame, { result = lisp_call_1(vertico.renderer, state); },
      {
        char *error = lisp_take_error();
        fprintf(stderr, "minibuffer renderer error: %s\n",
                error ? error : "unknown error");
        free(error);
      });
  lisp_drop(&result);
  lisp_drop(&state);
  current_buffer = saved_buffer;
  set_input_point(buffer, saved_point);
}

/// Rows

void vertico_set_row_function(Lisp function, Lisp column) {
  forget_rows();
  if (vertico.row_function) {
    lisp_drop(&vertico.row_function);
    lisp_drop(&vertico.column);
  }
  bool given = lisp_is_procedure(function);
  vertico.row_function = given ? lisp_own(function) : NULL;
  vertico.column = given ? lisp_own(column) : NULL;
}

static int64_t integer_value(Lisp variable, int64_t standard) {
  Lisp value = lisp_variable_ref(variable);
  int64_t number = lisp_is_integer(value) ? lisp_c_int(value) : standard;
  lisp_drop(&value);
  return number;
}

/* The first of COUNT rows, so that some are visible around the selection:
 * `vertico--compute-scroll' of Emacs. */
static int first_visible(int count) {
  int half = count / 2;
  int wanted = lisp_get_int("vertico-scroll-margin", 2);
  int margin = wanted < half ? wanted : half;
  if (margin < 0)
    margin = 0;
  int correction = wanted == half ? count - 2 * half - 1 : 0;
  int most = vertico.total > count ? vertico.total - count : 0;
  int low = vertico.index + margin + 1 - count;
  int high = vertico.index - (margin + correction);
  int first = high < vertico.scroll ? high : vertico.scroll;
  first = first > low ? first : low;
  first = first > 0 ? first : 0;
  return first < most ? first : most;
}

/* Have the text of rows FIRST to END.  False if Lisp failed. */
static bool make_rows(int first, int end) {
  if (!vertico.rows)
    vertico.rows = calloc((size_t)vertico.total, sizeof(*vertico.rows));
  if (!vertico.rows)
    return false;
  /* A wide candidate moves the column of all.  It only grows. */
  for (int tries = 0; tries < 8; tries++) {
    int made = 0;
    for (int i = first; i < end; i++) {
      if (vertico.rows[i])
        continue;
      Lisp name = lisp_from_locale_string(vertico.names[i]);
      Lisp row = lisp_call_1(vertico.row_function, name);
      lisp_drop(&name);
      if (!lisp_is_string(row)) {
        lisp_drop(&row);
        return false;
      }
      vertico.rows[i] = row;
      made++;
    }
    int64_t column = integer_value(vertico.column, 0);
    if (column == vertico.rows_column)
      return true;
    vertico.rows_column = column;
    if (made)
      forget_rows();
  }
  return true;
}

/* Insert the visible rows at START, the end of BUFFER, at once. */
static bool insert_rows(Buffer *buffer, size_t start) {
  int count = lisp_get_int("vertico-count", 10);
  int fitting = minibuffer_rows_left();
  count = count > 0 ? count : 10;
  count = count < fitting ? count : fitting;
  count = count > 1 ? count : 1;
  int first = vertico.scroll = first_visible(count);
  int end = first + count < vertico.total ? first + count : vertico.total;
  volatile bool made = false;
  LISP_PROTECT(frame, { made = make_rows(first, end); }, {
    char *error = lisp_take_error();
    fprintf(stderr, "minibuffer renderer error: %s\n",
            error ? error : "unknown error");
    free(error);
  });
  if (!made)
    return false;

  size_t bytes = 0;
  for (int i = first; i < end; i++)
    bytes += lisp_string_length(vertico.rows[i]) + 1;
  char *text = malloc(bytes + 1), *out = text;
  if (!text)
    return false;
  for (int i = first; i < end; i++) {
    size_t length = lisp_string_length(vertico.rows[i]);
    memcpy(out, lisp_c_string(vertico.rows[i]), length);
    out += length;
    *out++ = '\n';
  }
  buffer->rope = rope_insert_chars(buffer->rope, start, text, bytes);
  free(text);

  static Lisp index_property;
  lisp_cached_symbol(&index_property, "vertico-index");
  for (int i = first; i < end; i++) {
    Lisp row = vertico.rows[i];
    size_t length =
        lisp_string_characters(lisp_c_string(row), lisp_string_length(row));
    size_t name =
        lisp_string_characters(vertico.names[i], strlen(vertico.names[i]));
    string_props_insert(row, buffer, start);
    put_text_property(buffer, start, start + (name < length ? name : length),
                      index_property, lisp_from_int(i));
    if (i == vertico.index) /* To the end of the line: it may extend */
      textprop_add_face(buffer, start, start + length + 1,
                        lisp_from_int(face_id_from_name("vertico-current")));
    start += length + 1;
  }
  return true;
}

static double milliseconds(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (double)now.tv_sec * 1e3 + (double)now.tv_nsec / 1e6;
}

void vertico_render_later(void) {
  if (lisp_batch_mode())
    vertico_render();
  else
    vertico.pending = vertico_active();
}

void vertico_render_pending(void) {
  if (vertico.pending)
    vertico_render();
}

void vertico_render(void) {
  Buffer *buffer = minibuffer();
  vertico.pending = false;
  if (!vertico_active() || !buffer)
    return;
  bool profile = getenv("GLEMAX_PROFILE_COMPLETION_RENDER") != NULL;
  double started = profile ? milliseconds() : 0.0;

  vertico_clear();
  update_candidates();
  double computed = profile ? milliseconds() : 0.0;
  display_count(buffer);
  size_t end = rope_char_length(buffer->rope);
  display_prompt_selection(buffer, end);

  /* Rows never wrap; only a long input does. */
  Window *window = selected_frame->wm.minibuffer_window;
  float columns = window->width / selected_frame->column_width;
  buffer_set(lisp_from_locale_symbol("truncate-lines"),
             lisp_from_bool((float)buffer->pt < 0.8f * columns), buffer);

  minibuffer_rows_left(); // It remembers this while there are rows
  if (vertico.total) {
    vertico.rendered_start = end;
    vertico.rendered = true;
    buffer->rope = rope_insert_chars(buffer->rope, end, "\n", 1);
    if (!vertico.row_function || !insert_rows(buffer, end + 1)) {
      call_renderer(buffer, end + 1);
      size_t rows_end = rope_char_length(buffer->rope);
      buffer->rope = rope_insert_chars(buffer->rope, rows_end, "\n", 1);
      style_line_ends(buffer, end + 1);
    }
  }
  forget_lines(buffer);
  if (profile)
    fprintf(stderr, "vertico-render candidates=%d match_ms=%.3f total_ms=%.3f\n",
            vertico.total, computed - started, milliseconds() - started);
}

bool vertico_set_renderer(Lisp function) {
  if (vertico.renderer)
    lisp_drop(&vertico.renderer);
  vertico.renderer = lisp_is_false(function) ? NULL : lisp_own(function);
  vertico_set_row_function(LISP_NIL, LISP_NIL); // That of another renderer
  if (!vertico.renderer)
    vertico_clear();
  else if (vertico.rendered)
    vertico_render();
  return vertico.renderer != NULL;
}

bool minibuffer_vertico_mouse_select_at_point(void) {
  Buffer *buffer = minibuffer();
  if (!vertico_active() || current_buffer != buffer)
    return false;
  static Lisp property;
  lisp_cached_symbol(&property, "vertico-index");
  Lisp value = get_text_property(buffer, buffer->pt, property);
  if (!lisp_is_integer(value))
    return false;
  vertico_goto(lisp_to_int(value));
  vertico_render();
  return true;
}
