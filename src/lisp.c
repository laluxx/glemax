#include "condition.h"
#include "vc.h"
#include "format.h"
#include "lisp.h"
#include "buffer.h"
#include "debugger_report.h"
#include "edit.h"
#include "faces.h"
#include "fileio.h"
#include "frame.h"
#include "glemax.h"
#include "input.h"
#include "keychords.h"
#include "lisp.h"
#include "editing.h"
#include "keymaps.h"
#include "search.h"
#include "lisp_internal.h"
#include "marker.h"
#include "minibuf.h"
#include "modeline.h"
#include "monad_host.h"
#include "monad_image.h"
#include "paren.h"
#include "profiler_native.h"
#include "rope.h"
#include "isearch.h"
#include "textprop.h"
#include "theme.h"
#include "trace.h"
#include "treesit.h"
#include "window.h"
#include "wm.h"
#include <ctype.h>
#include <wctype.h>
#include <errno.h>
#include <inttypes.h>
#include <libgen.h>
#include <regex.h>
#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

static char *buffer_substring_c(Buffer *buf, size_t start, size_t len);
bool lisp_is_buffer_object(Lisp obj);
static void style_help_source_link(Buffer *buffer, const char *report,
                                   const char *token);
KeyChordMap *lisp_to_keymap(Lisp obj);
static Lisp lisp_monad_list_ref(Lisp value, Lisp index);
static Lisp lisp_mode_line_format_visible_p(void) {
  return lisp_from_bool(modeline_format_visible(current_buffer));
}
static Lisp call_interactively_with_name(Lisp proc, const char *command_name);
static void report_interactive_command_error(const char *command_name,
                                             const char *error_text,
                                             const char *phase);
static bool eval_last_sexp_print_value;
static bool which_key_popup_visible;
static uint64_t monad_debug_diagnostic_sequence;
/* Retain a transient map while its native dispatcher pointer is in use. */
static Lisp overriding_keymap_owner;

static void set_backtrace_buffer_mode(Buffer *buffer) {
  if (!buffer)
    return;
  Buffer *saved_buffer = current_buffer;
  current_buffer = buffer;

  /* Do not evaluate Monad code while unwinding an error.  Mode setup used to
   * call `(backtrace-mode)', which re-entered the same image from the error
   * boundary and could invalidate the command/value handles being unwound.
   * Install the already-published keymap and buffer state directly instead. */
  Lisp major_mode = lisp_from_locale_symbol("major-mode");
  Lisp mode_name = lisp_from_locale_symbol("debugger-mode");
  Lisp assigned = buffer_set(major_mode, mode_name, buffer);
  lisp_drop(&assigned);
  lisp_drop(&major_mode);
  lisp_drop(&mode_name);

  Lisp mode_label = lisp_from_locale_symbol("mode-name");
  Lisp label = lisp_from_utf8_string("Debugger");
  assigned = buffer_set(mode_label, label, buffer);
  lisp_drop(&assigned);
  lisp_drop(&mode_label);
  lisp_drop(&label);

  Lisp modeline_symbol = lisp_from_locale_symbol("mode-line-format");
  Lisp modeline = lisp_from_utf8_string(
      "  %b  │  n/p Frames  RET Help  s Source  d Details  TAB Next  q Close");
  assigned = buffer_set(modeline_symbol, modeline, buffer);
  lisp_drop(&assigned);
  lisp_drop(&modeline_symbol);
  lisp_drop(&modeline);

  Lisp map_symbol = lisp_from_locale_symbol("debugger-mode-map");
  Lisp map_value = lisp_variable_ref(map_symbol);
  lisp_drop(&map_symbol);
  if (!lisp_is_false(map_value)) {
    KeyChordMap *map = lisp_to_keymap(map_value);
    if (buffer->keymap_owner != LISP_NIL)
      lisp_gc_unprotect_object(buffer->keymap_owner);
    buffer->keymap_owner = map_value;
    lisp_gc_protect_object(buffer->keymap_owner);
    use_local_map(map, buffer);
  }
  lisp_drop(&map_value);
  buffer->read_only = true;
  current_buffer = saved_buffer;
}

static Lisp lisp_monad_substring(Lisp value, Lisp start, Lisp end) {
  /* The typed image materializes an omitted optional argument as Lisp nil;
   * accept both that representation and the C-side undefined sentinel. */
  bool omitted_end = LISP_UNBOUND_P(end) || lisp_nil_p(end) ||
                     (lisp_is_pair(end) && lisp_length(end) == 0);
  if (omitted_end) {
    end = lisp_int((int64_t)lisp_string_length(value));
    Lisp result = lisp_substring(value, start, end);
    lisp_drop(&end);
    return result;
  }
  return lisp_substring(value, start, end);
}

/* The bytes of CHARACTER, for a search. */
static const char *character_text(const char *function, Lisp character,
                                  char out[8]) {
  if (!lisp_is_int(character) || lisp_c_int(character) <= 0 ||
      lisp_c_int(character) > 0x10FFFF)
    lisp_wrong_type_arg(function, 2, character);
  out[utf8_encode((uint32_t)lisp_c_int(character), out)] = '\0';
  return out;
}

static Lisp character_position(const char *text, const char *found) {
  return lisp_int(
      found ? (int64_t)lisp_string_characters(text, (size_t)(found - text))
            : -1);
}

static Lisp lisp_monad_string_rindex(Lisp value, Lisp character) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string-rindex", 1, value);
  char wanted[8];
  character_text("string-rindex", character, wanted);
  const char *text = lisp_c_string(value), *last = NULL;
  for (const char *at = text; (at = strstr(at, wanted)); at++)
    last = at;
  return character_position(text, last);
}

/* Scheme/Emacs compatibility spelling used by migrated interactive code. */
static Lisp lisp_monad_string_index(Lisp value, Lisp character) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string-index", 1, value);
  char wanted[8];
  const char *text = lisp_c_string(value);
  return character_position(
      text, strstr(text, character_text("string-index", character, wanted)));
}

static Lisp lisp_monad_string_ref(Lisp value, Lisp index) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string-ref", 1, value);
  if (!lisp_is_int(index))
    lisp_wrong_type_arg("string-ref", 2, index);

  int64_t offset = lisp_c_int(index);
  const char *text = lisp_c_string(value);
  size_t length = lisp_string_length(value);
  size_t byte = offset < 0 ? length
                           : lisp_string_byte_offset(text, length,
                                                     (size_t)offset);
  if (byte >= length)
    lisp_errorf("string-ref", "index out of range");
  size_t width;
  return lisp_int(utf8_decode(text + byte, length - byte, &width));
}

static Lisp lisp_monad_string_split(Lisp value, Lisp separator) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string-split", 1, value);
  if (!lisp_is_int(separator))
    lisp_wrong_type_arg("string-split", 2, separator);
  const char *text = lisp_c_string(value);
  size_t length = lisp_string_length(value);
  unsigned char delimiter = (unsigned char)lisp_c_int(separator);
  Lisp reversed = lisp_own(LISP_NIL);
  size_t start = 0;
  for (size_t i = 0; i <= length; ++i) {
    if (i != length && (unsigned char)text[i] != delimiter)
      continue;
    Lisp part = lisp_string_n(text + start, i - start);
    Lisp cell = lisp_cons(part, reversed);
    lisp_drop(&part);
    lisp_drop(&reversed);
    reversed = cell;
    start = i + 1;
  }
  Lisp result = lisp_reverse(reversed);
  lisp_drop(&reversed);
  return result;
}

static Lisp lisp_monad_string_trim_right(Lisp value, Lisp predicate) {
  Lisp value_string = NULL;
  if (lisp_nil_p(value)) {
    value_string = lisp_string("");
    value = value_string;
  }
  if (lisp_is_int(value) && lisp_c_int(value) >= 0 &&
      lisp_c_int(value) <= 255) {
    char byte = (char)lisp_c_int(value);
    value_string = lisp_string_n(&byte, 1);
    value = value_string;
  }
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string-trim-right", 1, value);
  /* The image ABI uses nil/true sentinels for omitted optionals depending
   * on the call site; both mean “use the default whitespace predicate”. */
  if (lisp_nil_p(predicate) || lisp_true_p(predicate))
    predicate = NULL;
  if (!LISP_UNBOUND_P(predicate) && !lisp_is_procedure(predicate))
    lisp_wrong_type_arg("string-trim-right", 2, predicate);

  const char *text = lisp_c_string(value);
  size_t end = lisp_string_length(value);
  while (end > 0) {
    unsigned char byte = (unsigned char)text[end - 1];
    bool trim = false;
    if (LISP_UNBOUND_P(predicate)) {
      trim = isspace(byte) != 0;
    } else {
      Lisp character = lisp_int(byte);
      Lisp result = lisp_call_1(predicate, character);
      trim = lisp_is_true(result);
      lisp_drop(&result);
      lisp_drop(&character);
    }
    if (!trim)
      break;
    end--;
  }
  Lisp result = lisp_string_n(text, end);
  if (value_string)
    lisp_drop(&value_string);
  return result;
}

static Lisp lisp_monad_string_to_symbol(Lisp value) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string->symbol", 1, value);
  return lisp_symbol(lisp_c_string(value));
}

static Lisp lisp_monad_symbol_to_string(Lisp value) {
  /* In the compatibility image the empty list is the Lisp false/nil value;
   * predicates such as rainbow-mode's face filter may pass it through an
   * eager boolean expression.  Treating nil as the empty symbol spelling
   * keeps that path total without changing ordinary symbol conversion. */
  if (lisp_nil_p(value) || lisp_is_false(value))
    return lisp_string("");
  if (!lisp_is_symbol(value))
    lisp_wrong_type_arg("symbol->string", 1, value);
  return lisp_symbol_to_string(value);
}

static Lisp lisp_monad_string_equal(Lisp left, Lisp right) {
  if (!lisp_is_string(left) || !lisp_is_string(right))
    lisp_wrong_type_arg("string=?", 1, !lisp_is_string(left) ? left : right);
  return lisp_from_bool(strcmp(lisp_c_string(left), lisp_c_string(right)) == 0);
}

static Lisp lisp_monad_string_contains(Lisp value, Lisp needle) {
  /* A few legacy predicates pass a Char directly where the old adapter accepted
   * a one-character string.  Monad's Char ABI is an integer, so normalize that
   * boundary here while retaining strict errors for other values. */
  Lisp value_string = NULL;
  Lisp needle_string = NULL;
  if (lisp_is_int(value) && lisp_c_int(value) >= 0 &&
      lisp_c_int(value) <= 255) {
    char byte = (char)lisp_c_int(value);
    value_string = lisp_string_n(&byte, 1);
    value = value_string;
  }
  if (lisp_is_int(needle) && lisp_c_int(needle) >= 0 &&
      lisp_c_int(needle) <= 255) {
    char byte = (char)lisp_c_int(needle);
    needle_string = lisp_string_n(&byte, 1);
    needle = needle_string;
  }
  if (!lisp_is_string(value) || !lisp_is_string(needle))
    lisp_wrong_type_arg("string-contains?", 1,
                        !lisp_is_string(value) ? value : needle);
  Lisp result = lisp_from_bool(
      strstr(lisp_c_string(value), lisp_c_string(needle)) != NULL);
  if (value_string)
    lisp_drop(&value_string);
  if (needle_string)
    lisp_drop(&needle_string);
  return result;
}

/* Index-returning counterpart used by interactive renderers. Keep
 * string-contains as the historical truth predicate; callers that need a
 * stable character offset must ask explicitly for it. */
static Lisp lisp_monad_string_position(Lisp value, Lisp needle) {
  if (!lisp_is_string(value) || !lisp_is_string(needle))
    lisp_wrong_type_arg("string-position", 1,
                        !lisp_is_string(value) ? value : needle);
  const char *text = lisp_c_string(value);
  const char *found = strstr(text, lisp_c_string(needle));
  if (!found)
    return lisp_int(-1);
  return character_position(text, found);
}

static Lisp lisp_monad_string_prefix(Lisp prefix, Lisp value) {
  if (!lisp_is_string(prefix) || !lisp_is_string(value))
    lisp_wrong_type_arg("string-prefix?", 1,
                        !lisp_is_string(prefix) ? prefix : value);
  size_t length = lisp_string_length(prefix);
  return lisp_from_bool(
      length <= lisp_string_length(value) &&
      strncmp(lisp_c_string(prefix), lisp_c_string(value), length) == 0);
}

static Lisp lisp_monad_string_suffix(Lisp suffix, Lisp value) {
  if (!lisp_is_string(suffix) || !lisp_is_string(value))
    lisp_wrong_type_arg("string-suffix?", 1,
                        !lisp_is_string(suffix) ? suffix : value);
  size_t suffix_length = lisp_string_length(suffix);
  size_t value_length = lisp_string_length(value);
  return lisp_from_bool(
      suffix_length <= value_length &&
      strcmp(lisp_c_string(value) + value_length - suffix_length,
             lisp_c_string(suffix)) == 0);
}

static Lisp lisp_monad_string_ci_equal(Lisp left, Lisp right) {
  if (!lisp_is_string(left) || !lisp_is_string(right))
    lisp_wrong_type_arg("string-ci=?", 1, !lisp_is_string(left) ? left : right);
  return lisp_from_bool(strcasecmp(lisp_c_string(left), lisp_c_string(right)) ==
                        0);
}

static Lisp lisp_monad_string_prefix_ci(Lisp prefix, Lisp value) {
  if (!lisp_is_string(prefix) || !lisp_is_string(value))
    lisp_wrong_type_arg("string-prefix-ci?", 1,
                        !lisp_is_string(prefix) ? prefix : value);
  size_t length = lisp_string_length(prefix);
  return lisp_from_bool(
      length <= lisp_string_length(value) &&
      strncasecmp(lisp_c_string(prefix), lisp_c_string(value), length) == 0);
}

static Lisp lisp_monad_string_less(Lisp left, Lisp right) {
  if (!lisp_is_string(left) || !lisp_is_string(right))
    lisp_wrong_type_arg("string<?", 1, !lisp_is_string(left) ? left : right);
  return lisp_from_bool(strcmp(lisp_c_string(left), lisp_c_string(right)) < 0);
}

static Lisp lisp_monad_char_ci_equal(Lisp left, Lisp right) {
  int a = (int)lisp_c_int(left), b = (int)lisp_c_int(right);
  return lisp_from_bool(tolower((unsigned char)a) == tolower((unsigned char)b));
}

static Lisp lisp_monad_char_equal(Lisp left, Lisp right) {
  if (!lisp_is_int(left) || !lisp_is_int(right))
    lisp_wrong_type_arg("char=?", 1, !lisp_is_int(left) ? left : right);
  return lisp_from_bool(lisp_c_int(left) == lisp_c_int(right));
}

static Lisp lisp_monad_char_less(Lisp left, Lisp right) {
  if (!lisp_is_int(left) || !lisp_is_int(right))
    lisp_wrong_type_arg("char<?", 1, !lisp_is_int(left) ? left : right);
  return lisp_from_bool(lisp_c_int(left) < lisp_c_int(right));
}

static Lisp lisp_monad_eof_object(void) { return lisp_symbol("eof-object"); }

static Lisp lisp_monad_is_eof(Lisp value) {
  return lisp_from_bool(lisp_is_symbol(value) &&
                        strcmp(lisp_symbol_name(value), "eof-object") == 0);
}

static Lisp lisp_monad_open_input_string(Lisp source) {
  return lisp_open_input_string_port(source);
}

static Lisp lisp_monad_open_input_file(Lisp path) {
  if (!lisp_is_string(path))
    lisp_wrong_type_arg("open-input-file", 1, path);
  char *locale_path = lisp_to_locale_string(path);
  Lisp result = lisp_open_input_file_port(locale_path);
  free(locale_path);
  if (!result)
    lisp_errorf("open-input-file", "could not open input file");
  return result;
}

static Lisp lisp_monad_open_input_pipe(Lisp command) {
  if (!lisp_is_string(command))
    lisp_wrong_type_arg("open-input-pipe", 1, command);
  Lisp result = lisp_open_input_pipe_port(lisp_c_string(command));
  if (!result)
    lisp_errorf("open-input-pipe", "could not start command");
  return result;
}

static Lisp lisp_monad_input_port_p(Lisp value) {
  return lisp_from_bool(lisp_input_port_p(value));
}

static Lisp lisp_monad_current_input_port(void) {
  LispPort *port = lisp_current_input_port();
  return port ? lisp_wrap_port(port) : lisp_own(LISP_NIL);
}

static Lisp lisp_monad_read_char(Lisp port) {
  if (LISP_UNBOUND_P(port) || lisp_nil_p(port)) {
    LispPort *current = lisp_current_input_port();
    if (!current)
      return lisp_monad_eof_object();
    port = lisp_wrap_port(current);
  }
  bool eof = false;
  Lisp result = lisp_read_char_from_port(port, &eof);
  if (eof) {
    lisp_drop(&result);
    return lisp_monad_eof_object();
  }
  return result;
}

static Lisp lisp_monad_read(Lisp port) {
  if (LISP_UNBOUND_P(port) || lisp_nil_p(port)) {
    LispPort *current = lisp_current_input_port();
    if (!current)
      return lisp_monad_eof_object();
    port = lisp_wrap_port(current);
  }
  bool eof = false;
  Lisp result = lisp_read_datum_from_port(port, &eof);
  if (eof) {
    lisp_drop(&result);
    return lisp_monad_eof_object();
  }
  return result;
}

static Lisp lisp_monad_read_line(Lisp port) {
  if (LISP_UNBOUND_P(port) || lisp_nil_p(port)) {
    LispPort *current = lisp_current_input_port();
    if (!current)
      return lisp_monad_eof_object();
    port = lisp_wrap_port(current);
  }
  bool eof = false;
  Lisp result = lisp_read_line_from_port(port, &eof);
  if (eof) {
    lisp_drop(&result);
    return lisp_monad_eof_object();
  }
  return result;
}

static Lisp lisp_monad_close_input_port(Lisp port) {
  lisp_close_port(port);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_monad_string_case(Lisp value, bool upper) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg(upper ? "string-upcase" : "string-downcase", 1, value);
  size_t length = lisp_string_length(value);
  const char *text = lisp_c_string(value);
  char *copy = malloc(4 * length + 4); // Another case may be longer
  if (!copy)
    lisp_errorf("string-case", "out of memory");
  size_t size = 0;
  for (size_t at = 0; at < length;) {
    size_t width = 0;
    wint_t character = utf8_decode(text + at, length - at, &width);
    size += utf8_encode(
        (uint32_t)(upper ? towupper(character) : towlower(character)),
        copy + size);
    at += width ? width : 1;
  }
  Lisp result = lisp_string_n(copy, size);
  free(copy);
  return result;
}

static Lisp lisp_monad_string_downcase(Lisp value) {
  return lisp_monad_string_case(value, false);
}

static Lisp lisp_monad_string_upcase(Lisp value) {
  return lisp_monad_string_case(value, true);
}

/* These generic operations are part of Glemax's Monad image surface.
 * Monad's typed prelude has no Scheme-style run-time type predicates or
 * ports, so they cross through the same published C primitive path as editor
 * operations.  Characters currently share the public embed API's i64
 * representation; keep Char? false until that ABI has a distinct character
 * kind rather than misclassifying every integer as a character. */
static Lisp lisp_monad_boolean_p(Lisp value) {
  bool boolean = value && monad_value_kind(value) == MONAD_VALUE_BOOL;
  return lisp_from_bool(boolean);
}

static Lisp lisp_monad_number_p(Lisp value) {
  return lisp_from_bool(lisp_is_number(value));
}

static Lisp lisp_monad_float_p(Lisp value) {
  return lisp_from_bool(lisp_is_float(value));
}

static Lisp lisp_monad_string_p(Lisp value) {
  return lisp_from_bool(lisp_is_string(value));
}

static Lisp lisp_monad_char_p(Lisp value) {
  (void)value;
  return lisp_from_bool(false);
}

static Lisp lisp_monad_symbol_p(Lisp value) {
  return lisp_from_bool(lisp_is_symbol(value));
}

/* Live-image globals use MonadC's native RuntimeValue pointer ABI.  A list
 * produced by compiled `cons` therefore reaches a host primitive as RT_LIST,
 * not as an object-space CONS.  Normalize that one boundary before calling
 * the legacy-shaped list helpers; this preserves one evaluator while keeping
 * the editor's Lisp API honest. */
static Lisp lisp_monad_pair_p(Lisp value) {
  return lisp_from_bool(lisp_is_cons(value));
}

static Lisp lisp_monad_nil_p(Lisp value) {
  return lisp_from_bool(lisp_nil_p(value));
}

static Lisp lisp_monad_procedure_p(Lisp value) {
  return lisp_from_bool(lisp_is_procedure(value));
}

static Lisp lisp_monad_provide(Lisp feature) {
  if (!lisp_is_symbol(feature))
    lisp_wrong_type_arg("provide", 1, feature);
  const char *source = lisp_current_loading_source();
  if (source) {
    Lisp source_value = lisp_from_utf8_string(source);
    lisp_set_property(feature, "feature-source-file", source_value);
    lisp_drop(&source_value);
  }
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_feature_source_file(Lisp feature) {
  if (!lisp_is_symbol(feature))
    lisp_wrong_type_arg("%feature-source-file", 1, feature);
  bool found = false;
  Lisp source = lisp_property(feature, "feature-source-file", &found);
  if (!found) {
    lisp_drop(&source);
    return lisp_own(LISP_NIL);
  }
  return source;
}

static Lisp lisp_monad_loaded_module_source(Lisp library) {
  if (!lisp_is_string(library))
    lisp_wrong_type_arg("%loaded-module-source", 1, library);
  char *name = lisp_to_locale_string(library);
  const char *source = lisp_loaded_module_source(name);
  free(name);
  return source ? lisp_from_utf8_string(source) : lisp_own(LISP_NIL);
}

static Lisp lisp_monad_current_module(void) {
  /* Glemax exposes one persistent image, so the compatibility module is
   * represented by the image's global namespace rather than a second
   * module object. */
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_module_ref(Lisp module, Lisp symbol) {
  (void)module;
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("module-ref", 2, symbol);
  bool found = false;
  Lisp value = lisp_symbol_value(symbol, &found);
  if (!found) {
    lisp_drop(&value);
    return lisp_own(LISP_NIL);
  }
  return value;
}

/* These four operations are the compatibility view of the one persistent
 * Monad image.  They deliberately delegate to the editor's existing symbol
 * and variable substrate; they do not create a second module/evaluator. */
static Lisp lisp_monad_module_variable(Lisp module, Lisp symbol) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("module-variable", 2, symbol);
  return lisp_module_variable(module, symbol);
}

static Lisp lisp_monad_variable_ref(Lisp variable) {
  if (!lisp_is_symbol(variable))
    lisp_wrong_type_arg("variable-ref", 1, variable);
  return lisp_variable_ref(variable);
}

static Lisp lisp_monad_variable_bound_p(Lisp variable) {
  if (!lisp_is_symbol(variable))
    lisp_wrong_type_arg("variable-bound?", 1, variable);
  return lisp_variable_bound_p(variable);
}

static Lisp lisp_monad_defalias(Lisp alias, Lisp definition) {
  if (!lisp_is_symbol(alias))
    lisp_wrong_type_arg("defalias", 1, alias);

  Lisp value = lisp_own(definition);
  Lisp source_name = LISP_NIL;
  if (lisp_is_symbol(definition)) {
    bool bound = false;
    Lisp target = lisp_symbol_value(definition, &bound);
    if (bound && lisp_is_procedure(target)) {
      lisp_drop(&value);
      value = target;
      source_name = lisp_own(definition);
    } else {
      lisp_drop(&target);
    }
  } else if (lisp_is_procedure(definition)) {
    char *name = lisp_proc_name(definition);
    if (name && name[0] != '<')
      source_name = lisp_from_locale_symbol(name);
    free(name);
  }
  lisp_set_value(alias, value);
  if (!lisp_nil_p(source_name))
    lisp_set_property(alias, "definition-name", source_name);
  lisp_drop(&source_name);
  return lisp_own(alias);
}

/* The function that SYMBOL names, owned, or NULL. */
static Lisp symbol_function(Lisp symbol) {
  Lisp variable = lisp_module_variable(lisp_current_module(), symbol);
  Lisp function = lisp_is_true(variable) &&
                          lisp_is_true(lisp_variable_bound_p(variable))
                      ? lisp_variable_ref(variable)
                      : NULL;
  if (function && !lisp_is_procedure(function))
    lisp_drop(&function);
  char builtin[32];
  if (!function && snprintf(builtin, sizeof(builtin), "builtin-%s",
                            lisp_symbol_name(symbol)) < (int)sizeof(builtin))
    function = lisp_host_primitive(builtin); // Expanded in place in calls
  return function;
}

/* The function that FUNCTION, a function or its name, stands for, owned. */
Lisp lisp_called_function(const char *caller, Lisp function) {
  if (lisp_is_procedure(function))
    return lisp_own(function);
  if (!lisp_is_symbol(function) || lisp_nil_p(function))
    lisp_wrong_type_arg(caller, 1, function);
  Lisp named = symbol_function(function);
  if (!named) {
    char message[256];
    snprintf(message, sizeof(message),
             "Symbol’s function definition is void: %s",
             lisp_symbol_name(function));
    lisp_throw_with_message("void-function", lisp_cons(function, LISP_NIL),
                            strdup(message));
  }
  return named;
}

static Lisp lisp_fboundp(Lisp symbol) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("fboundp", 1, symbol);
  Lisp function = symbol_function(symbol);
  bool bound = function != NULL;
  lisp_drop(&function);
  return lisp_from_bool(bound);
}

static Lisp lisp_symbol_function(Lisp symbol) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("symbol-function", 1, symbol);
  Lisp function = symbol_function(symbol);
  return function ? function : lisp_own(LISP_NIL);
}

static Lisp lisp_monad_funcall(Lisp function, Lisp arguments) {
  Lisp called = lisp_called_function("funcall", function);
  Lisp result = lisp_apply_0(called, arguments);
  lisp_drop(&called);
  return result;
}

/* (apply FUNCTION ARGUMENT... LIST): the elements of LIST are the last
 * arguments. */
static Lisp lisp_monad_apply(Lisp function, Lisp arguments) {
  Lisp called = lisp_called_function("apply", function);
  Lisp reversed = lisp_reverse(arguments);
  Lisp spread = lisp_is_pair(reversed) ? lisp_own(lisp_car_borrowed(reversed))
                                       : lisp_own(LISP_NIL);
  if (!lisp_nil_p(spread) && !lisp_is_pair(spread))
    lisp_wrong_type_arg("apply", 2, spread);
  for (Lisp tail = lisp_is_pair(reversed) ? lisp_cdr_borrowed(reversed)
                                          : LISP_NIL;
       lisp_is_pair(tail); tail = lisp_cdr_borrowed(tail)) {
    Lisp longer = lisp_cons(lisp_car_borrowed(tail), spread);
    lisp_drop(&spread);
    spread = longer;
  }
  Lisp result = lisp_apply_0(called, spread);
  lisp_drop(&called);
  lisp_drop(&spread);
  lisp_drop(&reversed);
  return result;
}

static Lisp lisp_help_function_documentation(Lisp symbol) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("%help-function-documentation", 1, symbol);
  bool bound = false;
  Lisp module = lisp_current_module();
  Lisp variable = lisp_module_variable(module, symbol);
  lisp_drop(&module);
  Lisp procedure = NULL;
  if (lisp_is_true(variable) && lisp_is_true(lisp_variable_bound_p(variable))) {
    procedure = lisp_variable_ref(variable);
    bound = true;
  }
  lisp_drop(&variable);
  if (!bound)
    bound = glemax_monad_image_binding_value(
        lisp_monad_image(), lisp_symbol_name(symbol), &procedure);
  if (!bound)
    procedure = lisp_lookup(lisp_symbol_name(symbol), &bound);
  Lisp property = lisp_from_utf8_symbol("documentation");
  Lisp documentation = LISP_NIL;
  if (bound && lisp_is_true(lisp_procedure_p(procedure)))
    documentation = lisp_procedure_property(procedure, property);
  if (lisp_nil_p(documentation)) {
    lisp_drop(&documentation);
    documentation = lisp_object_property(symbol, property);
  }
  lisp_drop(&property);
  lisp_drop(&procedure);
  return documentation;
}

static Lisp lisp_monad_module_define(Lisp module, Lisp symbol, Lisp value) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("module-define!", 2, symbol);
  (void)module;
  lisp_set_value(symbol, lisp_own(value));
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_defined_p(Lisp symbol) {
  /* Scheme's `defined?' is normally syntax over an identifier.  Monad's
   * function bridge receives the already-evaluated argument, so accepting
   * an existing procedure/value preserves the useful Emacs/Glemax spelling
   * `(defined? fundamental-mode)' as well as the quoted-symbol form. */
  if (lisp_is_procedure(symbol))
    return lisp_own(LISP_T);
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("defined?", 1, symbol);
  bool found = false;
  Lisp value = lisp_symbol_value(symbol, &found);
  lisp_drop(&value);
  return lisp_from_bool(found);
}

static Lisp lisp_monad_string_concatenate(Lisp values) {
  size_t total = 0;
  for (Lisp cursor = lisp_own(values); lisp_is_cons(cursor);) {
    Lisp value = lisp_car(cursor);
    if (lisp_nil_p(value)) {
      lisp_drop(&value);
      Lisp next = lisp_cdr(cursor);
      lisp_drop(&cursor);
      cursor = next;
      continue;
    }
    if (!lisp_is_string(value)) {
      lisp_wrong_type_arg("string-concatenate", 1, value);
    }
    size_t length = lisp_string_length(value);
    if (length > SIZE_MAX - total - 1) {
      lisp_drop(&value);
      lisp_drop(&cursor);
      lisp_errorf("string-concatenate", "result is too large");
    }
    total += length;
    lisp_drop(&value);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }

  char *buffer = calloc(total + 1, 1);
  if (!buffer)
    lisp_errorf("string-concatenate", "out of memory");
  size_t offset = 0;
  for (Lisp cursor = lisp_own(values); lisp_is_cons(cursor);) {
    Lisp value = lisp_car(cursor);
    if (lisp_nil_p(value)) {
      lisp_drop(&value);
      Lisp next = lisp_cdr(cursor);
      lisp_drop(&cursor);
      cursor = next;
      continue;
    }
    size_t length = lisp_string_length(value);
    memcpy(buffer + offset, lisp_c_string(value), length);
    offset += length;
    lisp_drop(&value);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  Lisp result = lisp_string_n(buffer, total);
  free(buffer);
  return result;
}

static Lisp lisp_monad_string_length(Lisp value) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string-length", 1, value);
  return lisp_int((int64_t)lisp_string_characters(lisp_c_string(value),
                                                  lisp_string_length(value)));
}

static double monotonic_time_now(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_MONOTONIC, &now) != 0)
    lisp_errorf("monotonic-time", "clock_gettime failed");
  return (double)now.tv_sec + (double)now.tv_nsec / 1000000000.0;
}

/* Seconds since the epoch. */
static double wall_clock_now(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_REALTIME, &now) != 0)
    lisp_errorf("current-time", "clock_gettime failed");
  return (double)now.tv_sec + (double)now.tv_nsec / 1000000000.0;
}

static double last_activity_time;

void lisp_note_activity(void) {
  last_activity_time = monotonic_time_now();
  force_mode_line_update();
}

double lisp_last_activity_time(void) {
  if (last_activity_time == 0.0)
    lisp_note_activity();
  return last_activity_time;
}

static Lisp lisp_monad_monotonic_time(void) {
  return lisp_float(monotonic_time_now());
}

static Lisp lisp_timer_note_activity_native(void) {
  lisp_note_activity();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_timer_last_activity_time(void) {
  return lisp_float(lisp_last_activity_time());
}

static Lisp lisp_monad_string_to_number(Lisp value) {
  if (lisp_nil_p(value) || lisp_is_false(value))
    return lisp_from_bool(false);
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string->number", 1, value);
  const char *text = lisp_c_string(value);
  char *end = NULL;
  long long integer = strtoll(text, &end, 10);
  if (end && *end == '\0')
    return lisp_int((int64_t)integer);
  end = NULL;
  double real = strtod(text, &end);
  if (end && *end == '\0')
    return lisp_float(real);
  return lisp_from_bool(false);
}

static Lisp lisp_monad_number_to_string(Lisp value) {
  char text[64];
  if (lisp_is_int(value)) {
    snprintf(text, sizeof(text), "%" PRId64, lisp_c_int(value));
  } else if (lisp_is_float(value)) {
    lisp_format_float(lisp_c_double(value), text);
  } else {
    lisp_wrong_type_arg("number-to-string", 1, value);
  }
  return lisp_string(text);
}

static Lisp lisp_monad_char_to_string(Lisp value) {
  char text[8];
  return lisp_string(character_text("String", value, text));
}

/* Monad's character values are represented by integer code points.  Keep the
 * compatibility boundary explicit so the migrated Lisp can use the usual
 * string->list/list->string pair without introducing a second string model. */
static Lisp lisp_monad_string_to_list(Lisp value) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("string->list", 1, value);
  const char *text = lisp_c_string(value);
  size_t length = lisp_string_length(value);
  Lisp reversed = lisp_own(LISP_NIL);
  for (size_t at = 0; at < length;) {
    size_t width = 0;
    Lisp character = lisp_int(utf8_decode(text + at, length - at, &width));
    Lisp cell = lisp_cons(character, reversed);
    lisp_drop(&character);
    lisp_drop(&reversed);
    reversed = cell;
    at += width ? width : 1;
  }
  Lisp result = lisp_reverse(reversed);
  lisp_drop(&reversed);
  return result;
}

static Lisp lisp_monad_list_to_string(Lisp values) {
  size_t size = 1;
  for (Lisp rest = values; lisp_is_cons(rest); rest = lisp_cdr_borrowed(rest))
    size += 4;
  char *text = malloc(size + 4);
  if (!text)
    lisp_errorf("list->string", "out of memory");
  size_t length = 0;
  for (Lisp rest = values; lisp_is_cons(rest); rest = lisp_cdr_borrowed(rest)) {
    Lisp character = lisp_car_borrowed(rest);
    if (!lisp_is_int(character) || lisp_c_int(character) < 0 ||
        lisp_c_int(character) > 0x10FFFF) {
      free(text);
      lisp_wrong_type_arg("list->string", 1, character);
    }
    length += utf8_encode((uint32_t)lisp_c_int(character), text + length);
  }
  Lisp result = lisp_string_n(text, length);
  free(text);
  return result;
}

static Lisp lisp_monad_string_join(Lisp values, Lisp separator) {
  if (!lisp_is_string(separator))
    lisp_wrong_type_arg("string-join", 2, separator);
  size_t separator_length = lisp_string_length(separator);
  size_t total_length = 0;
  size_t item_count = 0;
  size_t capacity = 0;
  char *buffer = NULL;
  Lisp cursor = lisp_own(values);
  while (lisp_is_cons(cursor)) {
    Lisp item = lisp_car(cursor);
    if (!lisp_is_string(item)) {
      free(buffer);
      lisp_drop(&cursor);
      lisp_wrong_type_arg("string-join", 1, item);
    }
    size_t item_length = lisp_string_length(item);
    size_t separator_bytes = item_count ? separator_length : 0;
    if (total_length > SIZE_MAX - 1 ||
        separator_bytes > SIZE_MAX - 1 - total_length ||
        item_length > SIZE_MAX - 1 - total_length - separator_bytes) {
      lisp_drop(&item);
      lisp_drop(&cursor);
      free(buffer);
      lisp_errorf("string-join", "joined string is too large");
    }
    size_t new_length = total_length + separator_bytes + item_length;
    size_t required_capacity = new_length + 1;
    if (required_capacity > capacity) {
      size_t new_capacity = capacity ? capacity : 32;
      while (new_capacity < required_capacity) {
        if (new_capacity > SIZE_MAX / 2) {
          new_capacity = required_capacity;
          break;
        }
        new_capacity *= 2;
      }
      char *new_buffer = realloc(buffer, new_capacity);
      if (!new_buffer) {
        lisp_drop(&item);
        lisp_drop(&cursor);
        free(buffer);
        lisp_errorf("string-join", "out of memory");
      }
      buffer = new_buffer;
      capacity = new_capacity;
    }
    if (separator_bytes) {
      memcpy(buffer + total_length, lisp_c_string(separator), separator_bytes);
    }
    memcpy(buffer + total_length + separator_bytes, lisp_c_string(item),
           item_length);
    total_length = new_length;
    item_count++;
    lisp_drop(&item);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  lisp_drop(&cursor);
  if (!buffer) {
    buffer = malloc(1);
    if (!buffer)
      lisp_errorf("string-join", "out of memory");
  }
  buffer[total_length] = '\0';
  Lisp result = lisp_string_n(buffer, total_length);
  free(buffer);
  return result;
}

static Lisp lisp_monad_list_length(Lisp value) {
  int64_t count = 0;
  Lisp cursor = lisp_own(value);
  while (lisp_is_cons(cursor)) {
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
    if (count == INT64_MAX)
      lisp_errorf("list-length", "list is too long");
    count++;
  }
  bool proper = lisp_nil_p(cursor);
  lisp_drop(&cursor);
  if (!proper)
    lisp_wrong_type_arg("list-length", 1, value);
  return lisp_int(count);
}

static Lisp lisp_monad_list_ref(Lisp value, Lisp index) {
  int64_t wanted;
  if (lisp_is_int(index)) {
    wanted = lisp_c_int(index);
  } else if (lisp_is_float(index)) {
    double numeric = lisp_c_double(index);
    if (!isfinite(numeric) || numeric < 0.0 || numeric != floor(numeric) ||
        numeric > (double)INT64_MAX)
      lisp_wrong_type_arg("list-ref", 2, index);
    wanted = (int64_t)numeric;
  } else {
    lisp_wrong_type_arg("list-ref", 2, index);
  }
  if (wanted < 0)
    lisp_out_of_range("list-ref", index);
  Lisp cursor = lisp_own(value);
  for (int64_t i = 0; i < wanted; ++i) {
    if (!lisp_is_cons(cursor)) {
      lisp_drop(&cursor);
      lisp_out_of_range("list-ref", index);
    }
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  if (!lisp_is_cons(cursor)) {
    lisp_drop(&cursor);
    lisp_out_of_range("list-ref", index);
  }
  Lisp result = lisp_car(cursor);
  lisp_drop(&cursor);
  return result;
}

/// Functions the compiler otherwise expands in place

static double number_value(const char *who, int position, Lisp value) {
  if (!lisp_is_int(value) && !lisp_is_float(value))
    lisp_wrong_type_arg(who, position, value);
  return lisp_is_int(value) ? (double)lisp_c_int(value) : lisp_c_double(value);
}

static Lisp add_or_multiply(const char *name, Lisp numbers) {
  bool sum = *name == '+', exact = true;
  int64_t whole = sum ? 0 : 1;
  double real = (double)whole;
  int position = 1;
  for (Lisp at = numbers; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp value = lisp_car_borrowed(at);
    double number = number_value(name, position++, value);
    real = sum ? real + number : real * number;
    if (!lisp_is_int(value))
      exact = false;
    else if (exact)
      whole = sum ? whole + lisp_c_int(value) : whole * lisp_c_int(value);
  }
  return exact ? lisp_int(whole) : lisp_float(real);
}
static Lisp builtin_add(Lisp numbers) { return add_or_multiply("+", numbers); }
static Lisp builtin_multiply(Lisp numbers) {
  return add_or_multiply("*", numbers);
}

static Lisp subtract_or_divide(const char *name, Lisp first, Lisp rest) {
  bool subtract = *name == '-';
  double real = number_value(name, 1, first);
  bool exact = lisp_is_int(first);
  int64_t whole = exact ? lisp_c_int(first) : 0;
  if (!lisp_is_cons(rest)) {
    if (exact && !subtract && whole == 0)
      lisp_errorf(name, "arith-error");
    return exact ? lisp_int(subtract ? -whole : 1 / whole)
                 : lisp_float(subtract ? -real : 1 / real);
  }
  int position = 2;
  for (Lisp at = rest; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp value = lisp_car_borrowed(at);
    double number = number_value(name, position++, value);
    if (exact && lisp_is_int(value)) {
      int64_t operand = lisp_c_int(value);
      if (!subtract && operand == 0)
        lisp_errorf(name, "arith-error");
      whole = subtract ? whole - operand : whole / operand;
      real = (double)whole;
    } else {
      exact = false;
      real = subtract ? real - number : real / number;
    }
  }
  return exact ? lisp_int(whole) : lisp_float(real);
}
static Lisp builtin_subtract(Lisp first, Lisp rest) {
  return subtract_or_divide("-", first, rest);
}
static Lisp builtin_step(const char *name, Lisp number, int step) {
  if (lisp_is_float(number))
    return lisp_float(lisp_c_double(number) + step);
  if (!lisp_is_int(number))
    lisp_wrong_type_arg(name, 1, number);
  return lisp_int((int64_t)((uint64_t)lisp_c_int(number) + (uint64_t)(int64_t)step));
}
static Lisp builtin_increment(Lisp number) {
  return builtin_step("1+", number, 1);
}
static Lisp builtin_decrement(Lisp number) {
  return builtin_step("1-", number, -1);
}
static Lisp builtin_divide(Lisp first, Lisp rest) {
  return subtract_or_divide("/", first, rest);
}
static Lisp builtin_remainder(Lisp a, Lisp b) {
  if (!lisp_is_int(a))
    lisp_wrong_type_arg("%", 1, a);
  if (!lisp_is_int(b))
    lisp_wrong_type_arg("%", 2, b);
  if (lisp_c_int(b) == 0)
    lisp_errorf("%", "arith-error");
  return lisp_int(lisp_c_int(a) % lisp_c_int(b));
}

#define COMPARISON(function, name, operator)                                   \
  static Lisp function(Lisp first, Lisp rest) {                                \
    double left = number_value(name, 1, first);                                \
    bool holds = true;                                                         \
    int position = 2;                                                          \
    for (Lisp at = rest; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {       \
      double right = number_value(name, position++, lisp_car_borrowed(at));    \
      holds = holds && left operator right;                                    \
      left = right;                                                            \
    }                                                                          \
    return lisp_bool(holds);                                                   \
  }
COMPARISON(builtin_equal_numbers, "=", ==)
COMPARISON(builtin_unequal_numbers, "/=", !=)
COMPARISON(builtin_less, "<", <)
COMPARISON(builtin_at_most, "<=", <=)
COMPARISON(builtin_greater, ">", >)
COMPARISON(builtin_at_least, ">=", >=)
#undef COMPARISON

static Lisp builtin_car(Lisp list) { return lisp_own(lisp_car_borrowed(list)); }
static Lisp builtin_cdr(Lisp list) { return lisp_own(lisp_cdr_borrowed(list)); }
static Lisp builtin_cons(Lisp a, Lisp b) { return lisp_cons(a, b); }
static Lisp builtin_list(Lisp items) { return lisp_own(items); }
static Lisp builtin_not(Lisp value) { return lisp_bool(!lisp_is_true(value)); }
static Lisp builtin_equal(Lisp a, Lisp b) {
  return lisp_bool(lisp_equal(a, b));
}
static Lisp builtin_append(Lisp lists) {
  if (!lisp_is_cons(lists))
    return lisp_own(LISP_NIL);
  Lisp first = lisp_car_borrowed(lists), rest = lisp_cdr_borrowed(lists);
  if (!lisp_is_cons(rest))
    return lisp_own(first);
  Lisp result = builtin_append(rest);
  Lisp reversed = lisp_own(LISP_NIL);
  for (; lisp_is_cons(first); first = lisp_cdr_borrowed(first)) {
    Lisp cell = lisp_cons(lisp_car_borrowed(first), reversed);
    lisp_drop(&reversed);
    reversed = cell;
  }
  for (Lisp at = reversed; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp cell = lisp_cons(lisp_car_borrowed(at), result);
    lisp_drop(&result);
    result = cell;
  }
  lisp_drop(&reversed);
  return result;
}

/* The compiler refers to these when such a name is not that of a call. */
static void define_builtin_functions(void) {
  static const struct {
    const char *name;
    int required, rest;
    void *function;
  } functions[] = {
      {"builtin-car", 1, 0, builtin_car},
      {"builtin-cdr", 1, 0, builtin_cdr},
      {"builtin-cons", 2, 0, builtin_cons},
      {"builtin-list", 0, 1, builtin_list},
      {"builtin-not", 1, 0, builtin_not},
      {"builtin-null", 1, 0, builtin_not},
      {"builtin-1+", 1, 0, builtin_increment},
      {"builtin-1-", 1, 0, builtin_decrement},
      {"builtin-append", 0, 1, builtin_append},
      {"builtin-equal", 2, 0, builtin_equal},
      {"builtin-equal?", 2, 0, builtin_equal},
      {"builtin-+", 0, 1, builtin_add},
      {"builtin--", 1, 1, builtin_subtract},
      {"builtin-*", 0, 1, builtin_multiply},
      {"builtin-/", 1, 1, builtin_divide},
      {"builtin-%", 2, 0, builtin_remainder},
      {"builtin-=", 1, 1, builtin_equal_numbers},
      {"builtin-/=", 1, 1, builtin_unequal_numbers},
      {"builtin-!=", 1, 1, builtin_unequal_numbers},
      {"builtin-<", 1, 1, builtin_less},
      {"builtin-<=", 1, 1, builtin_at_most},
      {"builtin->", 1, 1, builtin_greater},
      {"builtin->=", 1, 1, builtin_at_least},
  };
  for (size_t i = 0; i < sizeof(functions) / sizeof(*functions); i++)
    lisp_c_define_gsubr_raw(functions[i].name, functions[i].required, 0,
                            functions[i].rest, functions[i].function);
}

static Lisp lisp_monad_eq(Lisp left, Lisp right) {
  /* Equality is a Lisp predicate, not an integer sentinel.  Returning the
   * native Bool object is essential for Scheme truthiness: integer zero is
   * true, while False and nil are the only false values. */
  return lisp_bool(lisp_eq(left, right));
}

static Lisp lisp_monad_test_escape_text(Lisp value) {
  if (!lisp_is_string(value))
    lisp_wrong_type_arg("test-escape-text", 1, value);
  const char *input = lisp_c_string(value);
  size_t length = lisp_string_length(value);
  if (length > (SIZE_MAX - 1) / 4)
    lisp_errorf("test-escape-text", "result is too large");
  char *buffer = malloc(length * 4 + 1);
  if (!buffer)
    lisp_errorf("test-escape-text", "out of memory");

  size_t offset = 0;
  for (size_t i = 0; i < length; i++) {
    const char *replacement = NULL;
    if ((unsigned char)input[i] == '\n')
      replacement = "|NL|";
    if ((unsigned char)input[i] == '\t')
      replacement = "|TAB|";
    if (replacement) {
      size_t replacement_length = strlen(replacement);
      memcpy(buffer + offset, replacement, replacement_length);
      offset += replacement_length;
    } else {
      buffer[offset++] = input[i];
    }
  }
  Lisp result = lisp_string_n(buffer, offset);
  free(buffer);
  return result;
}

static Lisp lisp_monad_test_normalize(Lisp value) {
  /* Emacs prints nil as false in the differential harness.  Monad's
   * object-space nil is the same Lisp false value; keep that distinction
   * at the formatting boundary instead of leaking the internal `()` spelling.
   */
  if (lisp_nil_p(value))
    return lisp_string("false");
  if (value && monad_value_kind(value) == MONAD_VALUE_BOOL)
    return lisp_string(monad_value_is_true(value) ? "true" : "false");
  if (lisp_is_string(value)) {
    const char *text = lisp_c_string(value);
    size_t length = lisp_string_length(value);
    char *buffer = malloc(length + 3);
    if (!buffer)
      lisp_errorf("test-normalize", "out of memory");
    buffer[0] = '"';
    memcpy(buffer + 1, text, length);
    buffer[length + 1] = '"';
    buffer[length + 2] = '\0';
    Lisp result = lisp_string_n(buffer, length + 2);
    free(buffer);
    return result;
  }
  char *printed = lisp_write_to_string(value);
  Lisp result = lisp_string(printed ? printed : "()");
  free(printed);
  return result;
}

static Lisp lisp_monad_test_quotient(Lisp left, Lisp right) {
  int64_t divisor = lisp_c_int(right);
  if (divisor == 0)
    lisp_errorf("quotient", "division by zero");
  return lisp_int(lisp_c_int(left) / divisor);
}

static Lisp lisp_monad_test_remainder(Lisp left, Lisp right) {
  int64_t divisor = lisp_c_int(right);
  if (divisor == 0)
    lisp_errorf("remainder", "division by zero");
  return lisp_int(lisp_c_int(left) % divisor);
}

static Lisp lisp_monad_display(Lisp value, Lisp port) {
  Lisp destination = port && !lisp_nil_p(port)
                         ? lisp_own(port)
                         : lisp_wrap_port(lisp_current_output_port());
  lisp_display(value, destination);
  lisp_drop(&destination);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_write(Lisp value, Lisp port) {
  Lisp destination = port && !lisp_nil_p(port)
                         ? lisp_own(port)
                         : lisp_wrap_port(lisp_current_output_port());
  lisp_write(value, destination);
  lisp_drop(&destination);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_force_output(Lisp value) {
  LispPort *port = value && !lisp_nil_p(value) ? lisp_port_from_lisp(value)
                                               : lisp_current_output_port();
  if (!port || port->input || port->closed)
    lisp_errorf("force-output", "expected an open output port");
  if (port->kind == PORT_FILE && fflush(port->file) != 0)
    lisp_errorf("force-output", "file flush failed");
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_open_output_file(Lisp path) {
  if (!lisp_is_string(path))
    lisp_wrong_type_arg("open-output-file", 1, path);
  return lisp_open_output_file_port(lisp_c_string(path));
}

static Lisp lisp_monad_dirname(Lisp path) {
  if (!lisp_is_string(path))
    lisp_wrong_type_arg("dirname", 1, path);
  char *copy = lisp_to_locale_string(path);
  if (!copy)
    lisp_errorf("dirname", "out of memory");
  Lisp result = lisp_string(dirname(copy));
  free(copy);
  return result;
}

static Lisp lisp_monad_mkdir(Lisp path) {
  if (!lisp_is_string(path))
    lisp_wrong_type_arg("mkdir", 1, path);
  if (mkdir(lisp_c_string(path), 0755) != 0)
    lisp_errorf("mkdir", "%s", strerror(errno));
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_output_port_p(Lisp value) {
  if (!lisp_is_host_ref(value, "port"))
    return lisp_bool(false);
  LispPort *port = lisp_port_from_lisp(value);
  return lisp_bool(port && !port->input && !port->closed);
}

static Lisp lisp_monad_port_closed_p(Lisp value) {
  return lisp_bool(lisp_port_from_lisp(value)->closed);
}

static Lisp lisp_monad_current_output_port(void) {
  return lisp_wrap_port(lisp_current_output_port());
}

static Lisp lisp_monad_close_output_port(Lisp value) {
  LispPort *port = lisp_port_from_lisp(value);
  if (port->input)
    lisp_wrong_type_arg("close-output-port", 1, value);
  lisp_close_port(value);
  return lisp_own(LISP_NIL);
}

static Lisp formatted_string(const char *who, Lisp format, Lisp args) {
  char *text = lisp_format_arguments(who, format, args);
  Lisp result = lisp_from_utf8_string(text);
  free(text);
  return result;
}

/* The text of an error or message.  Without arguments a lone percent sign
 * stands for itself. */
static Lisp format_message(const char *who, Lisp format, Lisp args) {
  if (!lisp_is_string(format)) {
    char *text = lisp_display_to_string(format);
    Lisp result = lisp_from_utf8_string(text ? text : "");
    free(text);
    return result;
  }
  const char *text = lisp_c_string(format);
  if (!lisp_is_cons(args) && !strstr(text, "%%"))
    return lisp_own(format);
  if (!strchr(text, '%') && strchr(text, '~')) { // A Scheme template
    Lisp port = lisp_open_output_string();
    Lisp ignored = lisp_simple_format(port, format, args);
    lisp_drop(&ignored);
    Lisp result = lisp_get_output_string(port);
    lisp_close_port(port);
    lisp_drop(&port);
    return result;
  }
  return formatted_string(who, format, args);
}

static Lisp lisp_format_message(Lisp format, Lisp args) {
  return format_message("format-message", format, args);
}

/* (format STRING ARGS...), or as in Scheme (format PORT TEMPLATE ARGS...). */
static Lisp lisp_monad_format(Lisp destination, Lisp rest) {
  if (lisp_is_string(destination))
    return formatted_string("format", destination, rest);
  Lisp template = lisp_is_cons(rest) ? lisp_car_borrowed(rest) : LISP_NIL;
  Lisp args = lisp_is_cons(rest) ? lisp_cdr_borrowed(rest) : LISP_NIL;
  if (!lisp_is_string(template))
    lisp_wrong_type_arg("format", 2, template);
  bool capture = !lisp_true_p(destination);
  Lisp port = capture ? lisp_open_output_string()
              : lisp_is_bool(destination)
                  ? lisp_wrap_port(lisp_current_output_port())
                  : lisp_own(destination);
  Lisp ignored = lisp_simple_format(port, template, args);
  lisp_drop(&ignored);
  Lisp result = capture ? lisp_get_output_string(port) : lisp_own(LISP_NIL);
  if (capture)
    lisp_close_port(port);
  lisp_drop(&port);
  return result;
}

static Lisp lisp_monad_with_output_to_file(Lisp path, Lisp procedure) {
  if (!lisp_is_procedure(procedure))
    lisp_wrong_type_arg("with-output-to-file", 2, procedure);
  Lisp value = lisp_monad_open_output_file(path);
  LispPort *port = lisp_port_from_lisp(value);
  LispPort *previous = lisp_current_output_port();
  ProtectedFrame frame;
  frame.previous = lisp_protected_top;
  lisp_protected_top = &frame;
  lisp_set_current_output_port(port);
  if (setjmp(frame.target)) {
    lisp_protected_top = frame.previous;
    lisp_set_current_output_port(previous);
    /* Restore the dynamic port and release the file before propagating
     * the unchanged error, including its original message and key. */
    if (port->file)
      fclose(port->file);
    port->file = NULL;
    port->closed = true;
    lisp_drop(&value);
    if (frame.previous)
      longjmp(frame.previous->target, 1);
    lisp_throw(lisp_throw_key, lisp_own(lisp_throw_data));
  }
  Lisp result = lisp_call_0(procedure);
  lisp_protected_top = frame.previous;
  lisp_set_current_output_port(previous);
  lisp_close_port(value);
  lisp_drop(&value);
  return result;
}

static Lisp lisp_monad_call_with_output_string(Lisp procedure) {
  if (!lisp_is_procedure(procedure))
    lisp_wrong_type_arg("call-with-output-string", 1, procedure);
  Lisp port = lisp_open_output_string();
  Lisp result = lisp_call_1(procedure, port);
  lisp_drop(&result);
  Lisp output = lisp_get_output_string(port);
  lisp_close_port(port);
  lisp_drop(&port);
  return output;
}

static Lisp lisp_monad_make_hash_table(void) {
  return lisp_make_hash_table(LISP_NIL);
}

static Lisp lisp_monad_hash_ref(Lisp table, Lisp key, Lisp fallback) {
  return lisp_hashq_ref(table, key, fallback);
}

static Lisp lisp_monad_hash_set(Lisp table, Lisp key, Lisp value) {
  lisp_hashq_set_x(table, key, value);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_hash_map_to_list(Lisp procedure, Lisp table) {
  return lisp_hash_map_to_list(procedure, table);
}

static Lisp lisp_monad_memq(Lisp item, Lisp list) {
  return lisp_memq(item, list);
}

static Lisp lisp_monad_memv(Lisp item, Lisp list) {
  return lisp_member(item, list);
}

static Lisp lisp_monad_member(Lisp item, Lisp list) {
  return lisp_member(item, list);
}

static Lisp lisp_monad_for_each(Lisp procedure, Lisp list) {
  if (!lisp_is_procedure(procedure))
    lisp_wrong_type_arg("for-each", 1, procedure);
  for (Lisp cursor = lisp_own(list); lisp_is_cons(cursor);) {
    Lisp item = lisp_car(cursor);
    Lisp result = lisp_call_1(procedure, item);
    lisp_drop(&result);
    lisp_drop(&item);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  return lisp_own(LISP_NIL);
}

static Lisp lisp_monad_assq(Lisp key, Lisp alist) {
  return lisp_assq(key, alist);
}

static Lisp lisp_monad_assq_ref(Lisp alist, Lisp key) {
  Lisp pair = lisp_assq(key, alist);
  if (!lisp_is_pair(pair))
    return lisp_own(LISP_NIL);
  Lisp value = lisp_cdr(pair);
  lisp_drop(&pair);
  return value;
}

static Lisp lisp_monad_acons(Lisp key, Lisp value, Lisp alist) {
  return lisp_acons(key, value, alist);
}

typedef struct MonadCatchCall {
  Lisp body;
  Lisp handler;
} MonadCatchCall;

static Lisp monad_catch_body(void *data) {
  MonadCatchCall *call = data;
  Lisp result = lisp_call(call->body, 0, NULL);
  GlemaxMonadPrimitiveArityError arity_error;
  if (glemax_monad_image_take_primitive_arity_error(&arity_error)) {
    lisp_drop(&result);
    char detail[256];
    if (arity_error.has_maximum && arity_error.minimum == arity_error.maximum)
      snprintf(detail, sizeof(detail),
               "%s: expected %zu argument%s, received %zu", arity_error.name,
               arity_error.minimum, arity_error.minimum == 1 ? "" : "s",
               arity_error.actual);
    else if (arity_error.has_maximum)
      snprintf(detail, sizeof(detail),
               "%s: expected %zu..%zu arguments, received %zu",
               arity_error.name, arity_error.minimum, arity_error.maximum,
               arity_error.actual);
    else
      snprintf(detail, sizeof(detail),
               "%s: expected at least %zu arguments, received %zu",
               arity_error.name, arity_error.minimum, arity_error.actual);
    Lisp thrown = lisp_list2(lisp_string(detail), LISP_NIL);
    lisp_throw("wrong-number-of-args", thrown);
  }
  return result;
}

static Lisp monad_catch_handler(void *data, Lisp key, Lisp thrown) {
  MonadCatchCall *call = data;
  Lisp args[] = {key, thrown};
  return lisp_call(call->handler, 2, args);
}

static Lisp lisp_monad_catch(Lisp tag, Lisp body, Lisp handler) {
  (void)tag; /* The compatibility image currently uses one catch domain. */
  if (!lisp_is_procedure(body) || !lisp_is_procedure(handler))
    lisp_errorf("catch", "expected body and handler procedures");
  MonadCatchCall call = {.body = body, .handler = handler};
  return lisp_c_catch(tag, monad_catch_body, &call, monad_catch_handler, &call);
}

/* Error reports own their property values. Never retain a borrowed evaluator
 * frame or a generation-dependent source pointer in an editor buffer. */
static void debugger_property(Buffer *buffer, size_t start, size_t end,
                              const char *name, Lisp value) {
  Lisp key = lisp_from_utf8_symbol(name);
  put_text_property(buffer, start, end, key, value);
  lisp_drop(&key);
  lisp_drop(&value);
}

typedef struct {
  Buffer *buffer;
  size_t offset;
} DebuggerStyle;

static void style_debugger_span(void *opaque, LispDebuggerSpanKind kind,
                                size_t start, size_t end, size_t index,
                                const char *text, size_t bytes) {
  DebuggerStyle *style = opaque;
  Buffer *buffer = style->buffer;
  start += style->offset;
  end += style->offset;
  if (start == end)
    return;
  if (kind == DEBUGGER_SPAN_ERROR)
    debugger_property(buffer, start, end, "face",
                      lisp_from_int(kind == DEBUGGER_SPAN_ERROR
                                        ? FACE_ERROR
                                        : FACE_FONT_LOCK_COMMENT));
  if (kind == DEBUGGER_SPAN_FRAME) {
    debugger_property(buffer, start, end, "backtrace-index",
                      lisp_from_size_t(index));
    debugger_property(buffer, start, end, "backtrace-function",
                      lisp_string_n(text, bytes));
    char *name = strndup(text, bytes);
    GlemaxMonadDefinitionInfo info = {0};
    if (name &&
        glemax_monad_image_definition_info(lisp_monad_image(), name, &info) &&
        info.has_source) {
      debugger_property(buffer, start, end, "backtrace-source",
                        lisp_from_locale_string(info.source_name));
      debugger_property(buffer, start, end, "backtrace-line",
                        lisp_from_uint32(info.line));
      debugger_property(buffer, start, end, "backtrace-column",
                        lisp_from_uint32(info.column));
    }
    free(name);
  }
  if (kind == DEBUGGER_SPAN_FUNCTION) {
    debugger_property(buffer, start, end, "face",
                      lisp_from_int(FACE_FONT_LOCK_FUNCTION_NAME));
    debugger_property(buffer, start, end, "button", lisp_own(LISP_T));
    debugger_property(buffer, start, end, "follow-link", lisp_own(LISP_T));
    debugger_property(buffer, start, end, "mouse-face",
                      lisp_from_utf8_symbol("highlight"));
    debugger_property(
        buffer, start, end, "help-echo",
        lisp_from_utf8_string(
            "Describe captured function; s visits captured definition source"));
    debugger_property(buffer, start, end, "action",
                      lisp_from_utf8_symbol("backtrace-button-action"));
  }
  if (kind == DEBUGGER_SPAN_SOURCE) {
    debugger_property(buffer, start, end, "face",
                      lisp_from_int(FACE_FONT_LOCK_FUNCTION_NAME));
    debugger_property(buffer, start, end, "button", lisp_own(LISP_T));
    debugger_property(buffer, start, end, "follow-link", lisp_own(LISP_T));
    debugger_property(buffer, start, end, "mouse-face",
                      lisp_from_utf8_symbol("highlight"));
    debugger_property(buffer, start, end, "backtrace-source",
                      lisp_string_n(text, bytes));
    debugger_property(buffer, start, end, "action",
                      lisp_from_utf8_symbol("backtrace-source-action"));
    debugger_property(
        buffer, start, end, "help-echo",
        lisp_from_utf8_string(
            "Visit the source file; no evaluator frame snapshot is available"));
  }
}

/* Interactive command failures are recoverable editor state. Keep a
 * structured, readable trace in the familiar *Backtrace* buffer and show it
 * in a bottom pane occupying roughly one quarter of the frame. Batch mode
 * keeps the same buffer contents and writes the diagnostic to stderr. */
static void report_interactive_command_error(const char *command_name,
                                             const char *error_text,
                                             const char *phase) {
  const char *name =
      command_name && *command_name ? command_name : "<anonymous>";
  const char *detail = error_text && *error_text
                           ? error_text
                           : "unknown interactive command error";
  size_t actual = 0, minimum = 0, maximum = 0;
  bool has_arity = lisp_take_call_arity_diagnostic(&actual, &minimum, &maximum);
  const monad_compiler_diagnostic_t *captured =
      has_arity ? NULL : glemax_monad_image_diagnostic(lisp_monad_image());
  if (captured && captured->message)
    detail = captured->message;
  const char *separator = strchr(detail, ':');
  size_t condition_length = separator ? (size_t)(separator - detail) : 0;
  if (!condition_length || condition_length > 63)
    condition_length = 12;
  char condition[64];
  if (strstr(detail, "callback recursion")) {
    snprintf(condition, sizeof(condition), "callback-recursion");
  } else if (separator && condition_length < sizeof(condition)) {
    memcpy(condition, detail, condition_length);
    condition[condition_length] = '\0';
  } else {
    memcpy(condition, "command-error", 14);
  }

  if (captured)
    snprintf(condition, sizeof(condition), "%s",
             captured->phase == MONAD_COMPILER_PHASE_PARSE  ? "syntax-error"
             : captured->phase == MONAD_COMPILER_PHASE_TYPE ? "type-error"
                                                            : "runtime-error");
  Buffer *error_buffer = get_buffer("*Backtrace*");
  if (!error_buffer)
    error_buffer = buffer_create("*Backtrace*");
  if (!error_buffer) {
    fprintf(stderr,
            "Debugger entered--Monad error: (%s)\n"
            "Command: %s\nPhase: %s\nMessage: %s\n",
            condition, name, phase ? phase : "interactive command", detail);
    fflush(stderr);
    return;
  }

  char compiler_context[2048];
  const char *phase_name = phase ? phase : "interactive command";
  if (captured && captured->source_name) {
    snprintf(compiler_context, sizeof(compiler_context), "%s · %s:%u:%u",
             phase_name, captured->source_name, captured->line,
             captured->column);
    phase_name = compiler_context;
  }
  LispDebuggerDiagnostic diagnostic = {
      .id = ++monad_debug_diagnostic_sequence,
      .condition = condition,
      .command = name,
      .phase = phase_name,
      .detail = detail,
      .has_arity = has_arity,
      .actual_arity = actual,
      .minimum_arity = minimum,
      .maximum_arity = maximum,
  };
  char *contents = lisp_render_debugger_report(&diagnostic);
  if (contents) {
    size_t old_length = rope_char_length(error_buffer->rope);
    error_buffer->read_only = false;
    size_t report_offset = 0;
    if (old_length == 0) {
      clear_text_properties(error_buffer);
      error_buffer->rope =
          rope_insert_chars(error_buffer->rope, 0, contents, strlen(contents));
      error_buffer->pt = 0;
    } else {
      static const char separator[] =
          "\n\n---------------- previous diagnostic ----------------\n\n";
      report_offset = old_length + sizeof(separator) - 1;
      error_buffer->rope = rope_insert_chars(error_buffer->rope, old_length,
                                             separator, sizeof(separator) - 1);
      error_buffer->rope = rope_insert_chars(error_buffer->rope, report_offset,
                                             contents, strlen(contents));
      error_buffer->pt = report_offset;
    }
    size_t report_end = rope_char_length(error_buffer->rope);
    debugger_property(error_buffer, report_offset, report_end,
                      "backtrace-detail", lisp_from_utf8_string(detail));
    DebuggerStyle style = {error_buffer, report_offset};
    lisp_debugger_report_spans(contents, style_debugger_span, &style);
    const monad_compiler_diagnostic_t *compiler = captured;
    if (compiler && compiler->source_name && compiler->line) {
      debugger_property(error_buffer, report_offset, report_end,
                        "backtrace-source",
                        lisp_from_utf8_string(compiler->source_name));
      debugger_property(error_buffer, report_offset, report_end,
                        "backtrace-line", lisp_from_uint32(compiler->line));
      debugger_property(error_buffer, report_offset, report_end,
                        "backtrace-column", lisp_from_uint32(compiler->column));
      debugger_property(error_buffer, report_offset, report_end,
                        "diagnostic-phase", lisp_from_int(compiler->phase));
      debugger_property(error_buffer, report_offset, report_end,
                        "diagnostic-message",
                        lisp_from_utf8_string(compiler->message));
      const char *output =
          glemax_monad_image_diagnostic_output(lisp_monad_image());
      if (output)
        debugger_property(error_buffer, report_offset, report_end,
                          "backtrace-detail", lisp_from_utf8_string(output));
      const char *newline = strchr(contents, '\n');
      size_t header_bytes =
          newline ? (size_t)(newline - contents) : strlen(contents);
      size_t header_end = 0;
      for (size_t i = 0; i < header_bytes; ++i)
        if (((unsigned char)contents[i] & 0xc0) != 0x80)
          ++header_end;
      debugger_property(error_buffer, report_offset, report_offset + header_end,
                        "button", lisp_own(LISP_T));
      debugger_property(error_buffer, report_offset, report_offset + header_end,
                        "action",
                        lisp_from_utf8_symbol("backtrace-source-action"));
      debugger_property(error_buffer, report_offset, report_offset + header_end,
                        "mouse-face", lisp_from_utf8_symbol("highlight"));
      debugger_property(
          error_buffer, report_offset, report_offset + header_end, "help-echo",
          lisp_from_utf8_string("Visit the compiler-reported error location"));
    }
    error_buffer->modified = false;
    error_buffer->read_only = false;
    set_backtrace_buffer_mode(error_buffer);
  }

  if (batch_mode || !selected_frame || !selected_frame->wm.root) {
    fputs(contents ? contents : detail, stderr);
    if (!contents || !strchr(contents, '\n') ||
        contents[strlen(contents) - 1] != '\n')
      fputc('\n', stderr);
    fflush(stderr);
    free(contents);
    return;
  }

  Window *window = get_buffer_window(error_buffer);
  if (!window) {
    int line_height =
        selected_frame->line_height > 0 ? selected_frame->line_height : 1;
    int quarter_lines =
        (int)(selected_frame->wm.root->height * 0.25f / (float)line_height);
    if (quarter_lines < 3)
      quarter_lines = 3;
    int split_size = -(quarter_lines - 1);
    Buffer *saved_buffer = current_buffer;
    current_buffer = error_buffer;
    window = split_root_window_below(split_size);
    if (!window)
      current_buffer = saved_buffer;
  }
  if (window) {
    window_show_buffer(window, error_buffer);
    Window *previous = selected_frame->wm.selected;
    if (previous && previous != window) {
      previous->point = current_buffer->pt;
      previous->is_selected = false;
    }
    window->is_selected = true;
    selected_frame->wm.selected = window;
    current_buffer = error_buffer;
    current_buffer->pt = window->point;
    switch_to_buffer(error_buffer);
    wm_recalculate_layout();
  } else {
    message("Command `%s` failed; see *Backtrace*", name);
  }
  free(contents);
}

void lisp_report_runtime_callback_error(const char *callback_name,
                                        const char *message_text) {
  report_interactive_command_error(
      callback_name ? callback_name : "Monad host callback",
      message_text ? message_text : "unknown host callback failure",
      "Monad/C runtime callback");
}

void call_interactively_monad_named(monad_value_t *proc,
                                    const char *command_name) {
  /* KeyChordBinding retains the procedure for the whole binding lifetime.
   * The old scheme_proc_for_monad_value() adapter added another object-space
   * retain on every dynamic keypress (and did not drop it), turning a
   * perfectly stable command identity into per-keystroke allocation and
   * retention.  Borrow that live identity across the call boundary. */
  Lisp scheme_proc = (Lisp)proc;
  if (!scheme_proc)
    return;
  Lisp previous_overriding_owner = overriding_keymap_owner;
  lisp_clear_call_arity_diagnostic();
  LISP_PROTECT(
      command_frame,
      {
        Lisp result = call_interactively_with_name(scheme_proc, command_name);
        lisp_drop(&result);
        /* A command can install a transient map while the platform dispatcher
         * is executing its binding.  Reassert a newly installed map before
         * that dispatch resumes; otherwise the next key can miss the map. */
        if (LISP_NIMP(overriding_keymap_owner) &&
            overriding_keymap_owner != previous_overriding_owner &&
            !keymap_get_overriding()) {
          KeyChordMap *map = lisp_to_keymap(overriding_keymap_owner);
          if (map)
            keymap_set_overriding(map);
        }
      },
      {
        char *message = lisp_take_error();
        const char *proc_name = command_name;
        size_t minimum = 0;
        size_t maximum = 0;
        monad_error_t info_error = {0};
        (void)monad_value_procedure_info(proc, &proc_name, &minimum, &maximum,
                                         &info_error);
        char max_arity[32];
        if (maximum == SIZE_MAX)
          snprintf(max_arity, sizeof(max_arity), "∞");
        else
          snprintf(max_arity, sizeof(max_arity), "%zu", maximum);
        size_t detail_length = message ? strlen(message) : 19;
        size_t report_length = detail_length + strlen(max_arity) + 192;
        char *report = malloc(report_length);
        if (report)
          snprintf(report, report_length,
                   "%s\nExpected signature: %zu..%s arguments\n"
                   "Help: C-h f %s",
                   message ? message : "unknown error", minimum, max_arity,
                   proc_name ? proc_name : "<anonymous>");
        report_interactive_command_error(
            proc_name, report ? report : "Interactive command failed.",
            "interactive dispatch");
        free(report);
        free(message);
      });
}

void call_interactively_monad(monad_value_t *proc) {
  call_interactively_monad_named(proc, NULL);
}

typedef struct NativeCommandEntry {
  char *name;
  LispNativeCommandAction action;
  struct NativeCommandEntry *next;
} NativeCommandEntry;

static NativeCommandEntry *native_command_entries;

void lisp_register_native_command(const char *name,
                                  LispNativeCommandAction action) {
  if (!name || !*name || !action)
    return;
  for (NativeCommandEntry *entry = native_command_entries; entry;
       entry = entry->next) {
    if (strcmp(entry->name, name) == 0) {
      entry->action = action;
      return;
    }
  }
  NativeCommandEntry *entry = calloc(1, sizeof(*entry));
  if (!entry)
    lisp_errorf("define-command", "out of memory");
  entry->name = strdup(name);
  if (!entry->name) {
    free(entry);
    lisp_errorf("define-command", "out of memory");
  }
  entry->action = action;
  entry->next = native_command_entries;
  native_command_entries = entry;
}

bool lisp_native_command_action(const char *name,
                                LispNativeCommandAction *action) {
  if (action)
    *action = NULL;
  if (!name)
    return false;
  for (NativeCommandEntry *entry = native_command_entries; entry;
       entry = entry->next) {
    if (strcmp(entry->name, name) == 0) {
      if (action)
        *action = entry->action;
      return true;
    }
  }
  return false;
}

/* Native key dispatch deliberately avoids the dynamic Monad call adapter,
 * but it still needs the editor's local throw boundary.  The normal path is
 * one direct function call; only a command error enters the diagnostic path. */
void lisp_run_native_command(LispNativeCommandAction action) {
  if (!action)
    return;
  lisp_clear_call_arity_diagnostic();
  LISP_PROTECT(
      command_frame, { action(); },
      {
        char *message = lisp_take_error();
        report_interactive_command_error("<native command>", message,
                                         "native command dispatch");
        free(message);
      });
}

/* The name of COMMAND for a key binding.  "" remembers that it has none, so
 * that no key press has to search for it again. */
static char *binding_name(Lisp command) {
  char *name = lisp_proc_name(command);
  return name ? name : strdup("");
}

static bool bind_value(KeyChordMap *map, const char *notation,
                       monad_value_t *proc) {
  if (!notation || !*notation || !proc || !lisp_is_procedure(proc))
    return false;
  /* Monad closures are wrapped in the same image-owned procedure object
   * used by command dispatch.  Read its live documentation property here
   * so bindings created from the image retain the human-facing command
   * description in which-key/describe-key instead of silently losing it at
   * the C boundary. */
  Lisp wrapper = scheme_proc_for_monad_value(proc);
  Lisp doc_value =
      lisp_object_property(wrapper, lisp_from_utf8_symbol("documentation"));
  char *doc =
      lisp_is_string(doc_value) ? lisp_to_locale_string(doc_value) : NULL;
  lisp_drop(&doc_value);
  LispNativeCommandAction native_action = NULL;
  char *name = binding_name(wrapper);
  bool native = name && lisp_native_command_action(name, &native_action);
  bool result =
      native ? keychord_bind_native_named(map, notation, native_action, proc,
                                          name, doc, PRESS | REPEAT)
             : keychord_bind_monad_named(map, notation, proc, name, doc,
                                         PRESS | REPEAT);
  free(name);
  free(doc);
  lisp_drop(&wrapper);
  return result;
}

bool lisp_keymap_bind_monad_value(const char *notation, monad_value_t *proc) {
  return bind_value(&keymap, notation, proc);
}

bool bind_command_in_map(KeyChordMap *map, const char *notation,
                         const char *command) {
  bool found = false;
  Lisp function = lisp_lookup(command, &found);
  monad_value_t *value =
      found && lisp_is_procedure(function) ? monad_value_for_scheme_proc(function)
                                           : NULL;
  bool bound = value && bind_value(map, notation, value);
  if (value)
    monad_value_release(value);
  lisp_drop(&function);
  return bound;
}

// Extract the human-readable message from Monad throw args.  Both Scheme
// `error' and C lisp_error carry a message template plus format arguments in
// the same positions; anything else is not recognized and returns NULL.
char *legacy_error_message(Lisp args) {
  if (lisp_is_pair(args) && lisp_is_pair(lisp_cdr(args)) &&
      lisp_is_string(lisp_cadr(args))) {
    Lisp msg = lisp_cadr(args);
    Lisp fargs = lisp_is_pair(lisp_cddr(args)) ? lisp_caddr(args) : LISP_NIL;

    Lisp port = lisp_open_output_string();
    if (lisp_is_null(fargs) || lisp_is_false(fargs))
      lisp_display(msg, port);
    else
      lisp_simple_format(port, msg, fargs);
    Lisp str = lisp_get_output_string(port);
    lisp_close_port(port);
    return lisp_to_locale_string(str);
  }
  return NULL;
}

// Error handler that captures error message with full details
Lisp error_handler(void *data, Lisp key, Lisp args) {
  (void)data;
  (void)key;
  Lisp port = lisp_open_output_string();

  char *msg = legacy_error_message(args);
  if (msg) {
    lisp_display(lisp_from_locale_string(msg), port);
    free(msg);
  } else {
    // Fallback
    lisp_display(args, port);
  }

  Lisp str = lisp_get_output_string(port);
  lisp_close_port(port);

  return str;
}

// Body function wrapper for lisp_c_catch
Lisp eval_string_body(void *data) {
  const char *str = (const char *)data;
  return lisp_c_eval_string(str);
}

static Lisp safe_eval_string(const char *str, bool *had_error) {
  Lisp result = LISP_NIL;
  char *error = lisp_eval_string_protected(str, &result);
  *had_error = error != NULL;
  free(error);
  return result;

  // Check if result is an error string (from our error_handler)
  if (lisp_is_string(result)) {
    char *str_result = lisp_to_locale_string(result);
    // Check if it contains common error keys
    if (strstr(str_result, "unbound-variable") ||
        strstr(str_result, "wrong-type-arg") ||
        strstr(str_result, "wrong-number-of-args") ||
        strstr(str_result, "misc-error") ||
        strstr(str_result, "out-of-range") ||
        strstr(str_result, "system-error")) {
      *had_error = true;
      return result;
    }
    free(str_result);
  }

  return result;
}

// Helper to convert Lisp to string for display
static char *lisp_to_display_string(Lisp obj) {
  Lisp str_port = lisp_open_output_string();

  if (lisp_is_string(obj)) {
    // For strings, add quotes manually but display the content
    lisp_display(lisp_from_locale_string("\""), str_port);
    lisp_display(obj, str_port);
    lisp_display(lisp_from_locale_string("\""), str_port);
  } else {
    // For other types, use write to get proper representation
    lisp_write(obj, str_port);
  }

  Lisp str_lisp = lisp_get_output_string(str_port);
  lisp_close_port(str_port);

  char *result = lisp_to_locale_string(str_lisp);
  return result;
}

// Centralized function to display evaluation results
// Respects eval-display-prompt and eval-prompt variables
static void display_eval_result(Lisp result, bool had_error) {
  if (had_error) {
    char *error_str = lisp_to_locale_string(result);
    message("%s", error_str);
    free(error_str);
  } else {
    char *result_str = lisp_to_display_string(result);

    bool display_prompt = lisp_get_bool("eval-display-prompt", true);

    if (display_prompt) {
      char *prompt = lisp_get_string("eval-prompt", "=> ");
      message("%s%s", prompt, result_str);
      free(prompt);
    } else {
      message("%s", result_str);
    }

    free(result_str);
  }
}

// Find the start of the last S-expression before point
static size_t find_sexp_start(Buffer *buf, size_t from_pos) {
  if (from_pos == 0)
    return 0;

  int paren_depth = 0;
  size_t pos = from_pos;

  // First, skip backwards over any whitespace
  while (pos > 0) {
    uint32_t ch = rope_char_at(buf->rope, pos - 1);
    if (ch != ' ' && ch != '\n' && ch != '\t') {
      break;
    }
    pos--;
  }

  if (pos == 0)
    return 0;

  // Check what's immediately before point (after skipping whitespace)
  uint32_t ch = rope_char_at(buf->rope, pos - 1);

  if (ch == ')' || ch == ']' || ch == '}') {
    // We're after a closing paren - find the matching opening paren
    paren_depth = 1;
    pos--;

    while (pos > 0 && paren_depth > 0) {
      ch = rope_char_at(buf->rope, pos - 1);

      if (ch == ')' || ch == ']' || ch == '}') {
        paren_depth++;
      } else if (ch == '(' || ch == '[' || ch == '{') {
        paren_depth--;
      }
      pos--;
    }

    // Now check for reader macros before the opening paren
    while (pos > 0) {
      ch = rope_char_at(buf->rope, pos - 1);
      // Check for quote ', backquote `, comma , or comma-at ,@
      if (ch == '\'' || ch == '`' || ch == ',') {
        pos--;
        // Handle ,@ (unquote-splicing)
        if (ch == ',' && pos > 0 && rope_char_at(buf->rope, pos - 1) == '@') {
          pos--;
        }
      } else if (ch == '#') {
        // Could be #' or other syntax like #t, #f
        // For safety, include the # if it's right before our sexp
        pos--;
      } else {
        break;
      }
    }

    return pos;
  } else {
    // We're after an atom (symbol, number, etc.) - find its start
    pos--;
    while (pos > 0) {
      uint32_t prev = rope_char_at(buf->rope, pos - 1);
      if (prev == ' ' || prev == '\n' || prev == '\t' || prev == '(' ||
          prev == ')' || prev == '[' || prev == ']' || prev == '{' ||
          prev == '}') {
        break;
      }
      pos--;
    }

    // Check for reader macros before the atom
    while (pos > 0) {
      ch = rope_char_at(buf->rope, pos - 1);
      if (ch == '\'' || ch == '`' || ch == ',') {
        pos--;
        if (ch == ',' && pos > 0 && rope_char_at(buf->rope, pos - 1) == '@') {
          pos--;
        }
      } else if (ch == '#') {
        pos--;
      } else {
        break;
      }
    }

    return pos;
  }
}
static char *eval_expression_print_format(Lisp value) {
  if (!lisp_is_integer(value))
    return NULL;

  long n = lisp_to_long(value);

  // Get eval-expression-print-maximum-character from Scheme
  long max_char = 127; // default fallback
  Lisp max_char_var = lisp_c_lookup("eval-expression-print-maximum-character");
  if (lisp_is_true(lisp_variable_bound_p(max_char_var))) {
    Lisp max_char_val = lisp_variable_ref(max_char_var);
    if (lisp_is_integer(max_char_val))
      max_char = lisp_to_long(max_char_val);
  }

  if (n >= 0 && n <= max_char) {
    char char_str[16] = {0};

    if (n == 0) {
      snprintf(char_str, sizeof(char_str), "#\\nul");
    } else if (n < 32) {
      // Monad named control characters
      const char *ctrl_names[] = {
          "nul", "soh", "stx",     "etx",    "eot",  "enq",    "ack", "bel",
          "bs",  "tab", "newline", "vt",     "page", "return", "so",  "si",
          "dle", "dc1", "dc2",     "dc3",    "dc4",  "nak",    "syn", "etb",
          "can", "em",  "sub",     "escape", "fs",   "gs",     "rs",  "us"};
      snprintf(char_str, sizeof(char_str), "#\\%s", ctrl_names[n]);
    } else if (n == 127) {
      snprintf(char_str, sizeof(char_str), "#\\delete");
    } else if (n >= 32 && n < 127) {
      snprintf(char_str, sizeof(char_str), "#\\%c", (char)n);
    }

    if (char_str[0]) {
      int len = snprintf(NULL, 0, " (#o%lo, #x%lx, %s)", n, n, char_str) + 1;
      char *buf = malloc(len);
      if (!buf)
        return NULL;
      snprintf(buf, len, " (#o%lo, #x%lx, %s)", n, n, char_str);
      return buf;
    }
  }

  int len = snprintf(NULL, 0, " (#o%lo, #x%lx)", n, n) + 1;
  char *buf = malloc(len);
  if (!buf)
    return NULL;
  snprintf(buf, len, " (#o%lo, #x%lx)", n, n);
  return buf;
}

/* The Monad REPL's ordinary evaluator auto-prints expression results to
 * stdout.  That is correct for a terminal REPL, but interactive editor
 * commands must route the result through Glemax's echo/message channel.
 * Capture only this short-lived evaluator output at the host boundary so
 * C-x C-e never writes user-visible results to the process stdout stream. */
static bool eval_monad_capture_stdout(const char *source, char **output) {
  if (output)
    *output = NULL;
  /* Use a temporary file rather than a pipe: a large printed value must not
   * deadlock the evaluator while it waits for a reader to drain a full
   * pipe.  The file is anonymous and is removed automatically on close. */
  FILE *capture = tmpfile();
  int saved_stdout = -1;
  bool captured = false;
  bool ok = false;
  if (capture) {
    fflush(stdout);
    saved_stdout = dup(STDOUT_FILENO);
    if (saved_stdout >= 0 && dup2(fileno(capture), STDOUT_FILENO) >= 0) {
      ok = lisp_monad_eval(source);
      fflush(stdout);
      (void)dup2(saved_stdout, STDOUT_FILENO);
      close(saved_stdout);
      saved_stdout = -1;
      captured = true;
    }
  }

  if (!captured) {
    if (saved_stdout >= 0)
      close(saved_stdout);
    if (capture)
      fclose(capture);
    /* Preserve the no-leak contract if descriptor setup failed.  There is
     * no result to display in this exceptional fallback, but diagnostics
     * still remain in the evaluator's normal error channel. */
    ok = lisp_monad_eval_quiet(source);
    if (!ok) {
      const char *detail =
          glemax_monad_image_last_diagnostic(lisp_monad_image());
      report_interactive_command_error(
          "Monad evaluation",
          detail ? detail : "Monad rejected the submitted form",
          "Monad expression evaluation");
    }
    return ok;
  }

  size_t used = 0;
  size_t capacity = 4096;
  char *buffer = malloc(capacity);
  if (buffer) {
    size_t got;
    if (fseek(capture, 0, SEEK_SET) != 0) {
      free(buffer);
      buffer = NULL;
    }
    while (buffer &&
           (got = fread(buffer + used, 1, capacity - used - 1, capture)) > 0) {
      used += got;
      if (capacity - used <= 1) {
        size_t next = capacity * 2;
        char *grown = realloc(buffer, next);
        if (!grown)
          break;
        buffer = grown;
        capacity = next;
      }
    }
    if (buffer)
      buffer[used] = '\0';
  }
  fclose(capture);

  if (!ok) {
    const char *detail = glemax_monad_image_last_diagnostic(lisp_monad_image());
    report_interactive_command_error(
        "Monad evaluation",
        detail ? detail : "Monad rejected the submitted form",
        "Monad expression evaluation");
  }

  if (output)
    *output = buffer;
  else
    free(buffer);
  return ok;
}

void lisp_eval_monad_expression(const char *source) {
  if (!source)
    return;
  char *output = NULL;
  /* Submit the user's form unchanged.  Wrapping it in `(display ...)' turns
   * a top-level `(define name value)' into a nested expression; the REPL
   * then cannot publish its persistent getter and the next evaluation sees
   * a missing host binding.  The REPL already prints ordinary values, and
   * capture routes that output to the editor without changing the AST. */
  bool ok = eval_monad_capture_stdout(source, &output);
  if (ok && output && *output) {
    size_t length = strlen(output);
    while (length && (output[length - 1] == '\n' || output[length - 1] == '\r'))
      output[--length] = '\0';
    if (length)
      message("%s", output);
  }
  free(output);
}

void eval_last_sexp(void) {
  size_t point = current_buffer->pt;
  if (point == 0) {
    message("Beginning of buffer");
    return;
  }
  size_t start = find_sexp_start(current_buffer, point);
  if (start >= point) {
    message("No expression before point");
    return;
  }
  size_t len = point - start;
  char *expr = buffer_substring_c(current_buffer, start, len);
  if (!expr) {
    message("Memory allocation failed");
    return;
  }
  /* C-x C-e is an image operation now: send the sexp to the same persistent
   * Monad evaluator used by M-: and --eval.  This keeps definitions and
   * side effects visible across commands instead of evaluating through the
   * transitional compatibility interpreter. */
  char *output = NULL;
  /* Preserve top-level definitions and other REPL forms exactly.  Result
   * printing is the evaluator's responsibility; the host only redirects
   * its output into the echo area or current buffer. */
  bool ok = eval_monad_capture_stdout(expr, &output);
  if (ok && output && *output) {
    /* The REPL printer terminates values with a newline.  Echo areas are
     * single logical messages, so remove only trailing line endings. */
    size_t output_len = strlen(output);
    while (output_len > 0 &&
           (output[output_len - 1] == '\n' || output[output_len - 1] == '\r'))
      output[--output_len] = '\0';
    if (output_len > 0) {
      if (eval_last_sexp_print_value)
        insert(output);
      else
        message("%s", output);
    }
  }
  free(output);
  free(expr);
}

void eval_region() {
  size_t start, end;
  region_bounds(&start, &end);

  if (start >= end) {
    message("Empty region");
    return;
  }

  size_t len = end - start;
  char *code = buffer_substring_c(current_buffer, start, len);
  if (!code) {
    message("Memory allocation failed");
    return;
  }

  bool had_error = false;
  Lisp result = safe_eval_string(code, &had_error);
  display_eval_result(result, had_error);

  free(code);
}

/* Evaluate `expr` and print its value, Emacs --eval style. Values that carry
 * no information (unspecified, as returned by mutating commands) print
 * nothing.
 *
 * A failing expression is not caught: Monad reports it with its usual
 * backtrace and terminates the process. Catching it here is not viable --
 * lisp_c_eval_string goes through read-and-eval, which signals an error by
 * throwing an intermediate `Backtrace:` condition that neither lisp_c_catch
 * nor Scheme's `catch` intercepts, so any handler ends up duplicating
 * Monad's own report instead of replacing it. Failing fast keeps the
 * diagnostics in one place and the exit status meaningful. */
static void legacy_eval_and_print(const char *expr) {
  Lisp value = lisp_c_eval_string(expr);
  if (value == LISP_UNSPECIFIED)
    return;
  char *shown = lisp_to_display_string(value);
  if (!shown)
    return;
  printf("%s\n", shown);
  fflush(stdout);
  free(shown);
}

void eval_buffer() {
  size_t len = rope_char_length(current_buffer->rope);
  if (len == 0) {
    message("Empty buffer");
    return;
  }

  char *code = buffer_substring_c(current_buffer, 0, len);
  if (!code) {
    message("Memory allocation failed");
    return;
  }

  bool had_error = false;
  Lisp result = safe_eval_string(code, &had_error);
  display_eval_result(result, had_error);

  free(code);
}

// Helper to get procedure name as string
static const char *legacy_proc_name(Lisp proc) {
  if (lisp_is_false(proc) || !lisp_is_true(lisp_procedure_p(proc))) {
    return NULL;
  }

  Lisp name = lisp_procedure_name(proc);
  if (lisp_is_false(name)) {
    return NULL;
  }

  return lisp_to_locale_string(lisp_symbol_to_string(name));
}

// Check if procedure matches a name
static bool legacy_is_proc_named(Lisp proc, const char *name) {
  const char *proc_name = legacy_proc_name(proc);
  if (!proc_name)
    return false;
  return strcmp(proc_name, name) == 0;
}

inline int clip_to_bounds(int lower, int num, int upper) {
  return max(lower, min(num, upper));
}

/// SCHEME BINDINGS

// NOT NEEDED

static Lisp lisp_char_or_string_p(Lisp object) {
  if (lisp_is_string(object)) {
    return LISP_T;
  }

  if (lisp_is_integer(object)) {
    // Check if it's a valid character codepoint (0 to 0x10FFFF)
    // but exclude surrogate pairs (0xD800 to 0xDFFF)
    if (lisp_is_unsigned_integer(object, 0, 0x10FFFF)) {
      uint32_t cp = lisp_to_uint32(object);
      if (cp >= 0xD800 && cp <= 0xDFFF) {
        return LISP_NIL; // Surrogate pairs are not valid characters
      }
      return LISP_T;
    }
  }

  return LISP_NIL;
}

/* Whether the next native command is to use the prefix argument that the user
 * gave rather than its default, because it is called interactively. */
static bool prefix_arg_for_call;

/* Run a command that Lisp called with ARG as its prefix argument. */
static void prefix_arg_scope_begin(PrefixArg *saved, Lisp arg,
                                   const char *who) {
  bool interactive = prefix_arg_for_call;
  prefix_arg_for_call = false;
  *saved = prefix_arg();
  /* The image passes `t' for some arguments that were left out. */
  bool omitted = LISP_UNBOUND_P(arg) || lisp_is_null(arg) ||
                 (lisp_is_symbol(arg) && strcmp(lisp_symbol_name(arg), "t") == 0);
  if (omitted && interactive)
    return;
  PrefixArg argument = {0};
  if (!omitted && !prefix_arg_from_lisp(arg, &argument))
    lisp_wrong_type_arg(who, 1, arg);
  prefix_arg_set(argument);
}

static void prefix_arg_scope_end(const PrefixArg *saved) {
  prefix_arg_set(*saved);
}

static Lisp lisp_insert(Lisp rest) {
  // Iterate through all arguments
  while (!lisp_is_null(rest)) {
    Lisp arg = lisp_car(rest);

    if (lisp_is_integer(arg)) {
      // Single character (codepoint) - convert to string
      uint32_t codepoint = lisp_to_uint32(arg);

      // Validate codepoint range
      if (codepoint >= 0x110000 ||
          (codepoint >= 0xD800 && codepoint <= 0xDFFF)) {
        lisp_wrong_type_arg("insert", 0, arg);
      }

      char utf8[5] = {0};
      size_t len = utf8_encode(codepoint, utf8);

      if (len > 0) {
        utf8[len] = '\0';
        insert(utf8);
      }
    } else if (lisp_is_string(arg)) {
      char *text = lisp_to_utf8_string(arg);
      insert(text);
      free(text);
    } else {
      lisp_wrong_type_arg("insert", 0, arg);
    }

    rest = lisp_cdr(rest);
  }

  return LISP_UNSPECIFIED;
}

/* A fixed-prefix entry point keeps the common one-argument image call on a
 * concrete ABI.  The erased rest adapter above is retained for legacy C-side
 * callers, but the Monad compiler cannot safely infer the editor's variadic
 * Scheme convention from it. */
static void insert_string_or_character(Lisp value, int position) {
  if (lisp_is_string(value)) {
    char *text = lisp_to_utf8_string(value);
    insert(text);
    free(text);
    return;
  }
  if (lisp_is_int(value)) {
    uint32_t codepoint = lisp_to_uint32(value);
    if (codepoint >= 0x110000 || (codepoint >= 0xD800 && codepoint <= 0xDFFF))
      lisp_wrong_type_arg("insert", position, value);
    char utf8[5] = {0};
    size_t length = utf8_encode(codepoint, utf8);
    utf8[length] = '\0';
    insert(utf8);
    return;
  }
  lisp_wrong_type_arg("insert", position, value);
}

static Lisp lisp_monad_insert(Lisp values) {
  int position = 1;
  for (Lisp at = values; lisp_is_cons(at); at = lisp_cdr_borrowed(at))
    insert_string_or_character(lisp_car_borrowed(at), position++);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_quoted_insert(Lisp arg) {
  PrefixArg prefix;
  prefix_arg_scope_begin(&prefix, arg, "quoted-insert");
  quoted_insert();
  prefix_arg_scope_end(&prefix);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_delete_blank_lines(void) {
  delete_blank_lines();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_back_to_indentation(void) {
  back_to_indentation();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_setq_primitive(Lisp symbol, Lisp value) {
  return lisp_own(lisp_setq_impl(symbol, value));
}

/* Name of the command or function PROCEDURE, or the empty string. */
static Lisp lisp_command_procedure_name(Lisp procedure) {
  char *name =
      lisp_is_procedure(procedure) ? lisp_proc_name(procedure) : NULL;
  Lisp result = lisp_from_locale_string(name ? name : "");
  free(name);
  return result;
}

static Lisp lisp_set_mark(Lisp pos) {
  size_t position;
  if (lisp_is_marker(pos)) {
    Marker *marker = lisp_to_marker_checked(pos);
    if (!marker->buffer || marker->buffer != current_buffer)
      lisp_misc_error("set-mark", "Marker is not in the current buffer: ~S",
                      lisp_list_1(pos));
    position = marker->position;
  } else {
    if (!lisp_is_integer(pos))
      lisp_wrong_type_arg("set-mark", 1, pos);
    position = lisp_to_size_t(pos);
  }
  set_mark(position);
  return LISP_UNSPECIFIED;
}

// TODO With positive ARG activate transient-mark-mode.
static Lisp lisp_exchange_point_and_mark(Lisp arg) {
  PrefixArg prefix;
  prefix_arg_scope_begin(&prefix, arg, "exchange-point-and-mark");
  exchange_point_and_mark();
  prefix_arg_scope_end(&prefix);
  return LISP_UNSPECIFIED;
}

static size_t lisp_buffer_position(const char *who, int argno, Lisp value) {
  size_t max = rope_char_length(current_buffer->rope);
  if (!lisp_is_integer(value))
    lisp_wrong_type_arg(who, argno, value);
  if (!lisp_is_unsigned_integer(value, 0, max)) {
    lisp_throw("args-out-of-range", lisp_list_2(value, lisp_from_size_t(max)));
  }
  return lisp_to_size_t(value);
}

static Lisp lisp_delete_region(Lisp beg_lisp, Lisp end_lisp) {
  size_t beg = lisp_buffer_position("delete-region", 1, beg_lisp);
  size_t end = lisp_buffer_position("delete-region", 2, end_lisp);
  delete_region_range(beg, end);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_kill_region(Lisp beg_lisp, Lisp end_lisp) {
  size_t beg = lisp_buffer_position("kill-region", 1, beg_lisp);
  size_t end = lisp_buffer_position("kill-region", 2, end_lisp);
  kill_region_range(beg, end);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_activate_mark(void) {
  activate_mark();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_deactivate_mark(void) {
  deactivate_mark();
  return LISP_UNSPECIFIED;
}

/// Arg

static Lisp sym_interactive_spec = NULL;
static Lisp sym_interactive_arguments_as_list = NULL;

void init_interactive_system(void) {
  // Just a plain Scheme variable, not a parameter object
  lisp_c_define("current-interactive-proc", LISP_NIL);

  sym_interactive_spec = lisp_from_utf8_symbol("interactive-spec");
  lisp_gc_protect_object(sym_interactive_spec);
  sym_interactive_arguments_as_list =
      lisp_from_utf8_symbol("interactive-arguments-as-list");
  lisp_gc_protect_object(sym_interactive_arguments_as_list);
}

static bool interactive_arguments_as_list(Lisp proc) {
  if (!sym_interactive_arguments_as_list)
    return false;
  Lisp property =
      lisp_procedure_property(proc, sym_interactive_arguments_as_list);
  bool enabled = lisp_is_true(property);
  lisp_drop(&property);
  return enabled;
}

// Consume the rest of the current interactive-spec line (up to '\n' or end of
// spec) into `dst`, falling back to `fallback` when the spec supplies no prompt
// text.  `*p` is left just past the terminating newline.  `dst` is always
// NUL-terminated and silently truncated to `dstsz - 1` characters.
static void read_spec_prompt(const char **p, char *dst, size_t dstsz,
                             const char *fallback) {
  const char *s = *p;
  size_t i = 0;

  while (*s && *s != '\n' && i < dstsz - 1)
    dst[i++] = *s++;

  if (i == 0) {
    size_t n = strlen(fallback);
    if (n > dstsz - 1)
      n = dstsz - 1;
    memcpy(dst, fallback, n);
    i = n;
  }
  dst[i] = '\0';

  if (*s == '\n')
    s++;
  *p = s;
}

static Lisp read_interactive_args(const char *spec) {
  if (!spec || *spec == '\0')
    return LISP_NIL;

  Lisp args = LISP_NIL;
  const char *p = spec;

  while (*p) {
    switch (*p) {

    case 'p': {
      args = lisp_append(
          lisp_list_2(args, lisp_list_1(lisp_from_int(get_prefix_arg()))));
      p++;
      break;
    }

    case 'P': {
      Lisp raw = prefix_arg_to_lisp(prefix_arg());
      args = lisp_append(lisp_list_2(args, lisp_list_1(raw)));
      p++;
      break;
    }

    case 'r': {
      if (current_buffer->region.mark < 0) {
        message("The mark is not set now, so there is no region");
        return LISP_NIL;
      }
      size_t pt = current_buffer->pt;
      size_t mark = (size_t)current_buffer->region.mark;
      size_t start = pt < mark ? pt : mark;
      size_t end = pt < mark ? mark : pt;
      args = lisp_append(lisp_list_2(
          args, lisp_list_2(lisp_from_size_t(start), lisp_from_size_t(end))));
      p++;
      break;
    }

      /* case 'r': { */
      /*     if (!current_buffer->region.active || current_buffer->region.mark <
       * 0) { */
      /*         message("The mark is not set now, so there is no region"); */
      /*         return LISP_NIL; */
      /*     } */
      /*     size_t pt    = current_buffer->pt; */
      /*     size_t mark  = (size_t)current_buffer->region.mark; */
      /*     size_t start = pt < mark ? pt : mark; */
      /*     size_t end   = pt < mark ? mark : pt; */
      /*     args = lisp_append(lisp_list_2(args, */
      /*             lisp_list_2(lisp_from_size_t(start), */
      /*                        lisp_from_size_t(end)))); */
      /*     p++; */
      /*     break; */
      /* } */

    case 's': {
      p++;
      char prompt[256];
      read_spec_prompt(&p, prompt, sizeof(prompt), "");

      Lisp hist = lisp_from_locale_symbol("minibuffer-history");
      char *input = read_from_minibuffer(prompt, NULL, hist);
      if (!input)
        return LISP_NIL;
      args = lisp_append(
          lisp_list_2(args, lisp_list_1(lisp_from_locale_string(input))));
      free(input);
      break;
    }

    case 'n': {
      p++;
      char prompt[256];
      read_spec_prompt(&p, prompt, sizeof(prompt), "Number: ");

      Lisp hist = lisp_from_locale_symbol("minibuffer-history");
      char *input = read_from_minibuffer(prompt, NULL, hist);
      if (!input)
        return LISP_NIL;
      int n = atoi(input);
      free(input);
      args = lisp_append(lisp_list_2(args, lisp_list_1(lisp_from_int(n))));
      break;
    }

    case 'B':
    case 'b': {
      // 'b' — default is current buffer
      // 'B' — default is other-buffer (like switch-to-buffer)
      bool is_B = (*p == 'B');
      p++;
      char base_prompt[256];
      read_spec_prompt(&p, base_prompt, sizeof(base_prompt),
                       is_B ? "Switch to buffer" : "Buffer");

      Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
      Buffer *def_buf = is_B ? other_buffer() : current_buffer;

      // Build completion list — 'B' excludes current buffer like Emacs
      Lisp buffer_names = LISP_NIL;
      Buffer *buf = all_buffers;
      do {
        if (buf != minibuf && !(is_B && buf == current_buffer))
          buffer_names =
              lisp_cons(lisp_from_locale_string(buf->name), buffer_names);
        buf = buf->next;
      } while (buf != all_buffers);

      // Build prompt with default, e.g. "Switch to buffer (default foo): "
      char full_prompt[512];
      snprintf(full_prompt, sizeof(full_prompt),
               "%s (default %s): ", base_prompt,
               def_buf ? def_buf->name : "none");

      Lisp hist = lisp_from_locale_symbol("buffer-name-history");
      minibuffer_set_read_options(is_B, def_buf ? def_buf->name : NULL);
      char *input = read_from_minibuffer_with_completion_display(
          full_prompt, NULL, buffer_names, LISP_NIL, hist,
          MINIBUFFER_COMPLETION_BUFFER_MARGINALIA);
      minibuffer_set_read_options(false, NULL);
      if (!input)
        return LISP_NIL;

      // Empty input -> use default
      const char *chosen = (*input) ? input : (def_buf ? def_buf->name : "");
      args = lisp_append(
          lisp_list_2(args, lisp_list_1(lisp_from_locale_string(chosen))));
      free(input);
      break;
    }

    case 'F':
    case 'f': {
      p++;
      char prompt[256];
      read_spec_prompt(&p, prompt, sizeof(prompt), "File: ");
      Lisp read_file_name_func =
          lisp_variable_ref(lisp_c_lookup("read-file-name"));
      Lisp prompt_value = lisp_from_locale_string(prompt);
      Lisp result = lisp_call_1(read_file_name_func, prompt_value);
      lisp_drop(&prompt_value);
      lisp_drop(&read_file_name_func);
      if (lisp_is_false(result) ||
          (lisp_is_string(result) && lisp_string_length(result) == 0)) {
        lisp_drop(&result);
        return LISP_NIL;
      }
      args = lisp_append(lisp_list_2(args, lisp_list_1(result)));
      lisp_drop(&result);
      break;
    }

    default:
      p++;
      break;
    }
  }

  return args;
}

typedef struct {
  Lisp proc;
  Lisp args;
} ApplyData;

static Lisp apply_body(void *data) {
  ApplyData *d = (ApplyData *)data;
  /* Monad rest-argument closures receive their argument sequence as one
   * list at the dynamic C ABI boundary.  Keep interactive dispatch aligned
   * with ordinary compiled Monad calls for commands carrying this marker. */
  if (interactive_arguments_as_list(d->proc))
    return lisp_call_1(d->proc, d->args);
  /* Keep the common one-argument interactive path on the same direct call
   * adapter as ordinary Lisp invocation.  It avoids re-materialising a
   * transient list through the generic apply bridge (notably for native
   * `f' readers such as find-file). */
  size_t argc = lisp_length(d->args);
  if (argc == 0)
    return lisp_call_0(d->proc);
  if (argc == 1)
    return lisp_call_1(d->proc, lisp_car(d->args));
  return lisp_apply_0(d->proc, d->args);
}

static Lisp canonical_command_with_name(Lisp proc, const char *known_name,
                                        bool *owned) {
  if (owned)
    *owned = false;
  char *owned_name = NULL;
  const char *name = known_name;
  if (!name) {
    owned_name = lisp_proc_name(proc);
    name = owned_name;
  }
  if (!name || !*name || !lisp_lookup_definition_is_command(name)) {
    free(owned_name);
    return proc;
  }
  bool found = false;
  /* Interactive metadata belongs to the editor-owned command object. A
   * second lookup through the live Monad image can materialize a transient
   * closure wrapper; dropping that wrapper after a REPL image mutation used
   * to release a value that was no longer owned by this object space. */
  Lisp candidate = lisp_lookup_canonical_command(name, &found);
  free(owned_name);
  if (found && lisp_is_true(lisp_procedure_p(candidate))) {
    if (owned)
      *owned = true;
    return candidate;
  }
  lisp_drop(&candidate);
  return proc;
}

static Lisp canonical_command(Lisp proc, bool *owned) {
  return canonical_command_with_name(proc, NULL, owned);
}

/* `current-interactive-proc' is written twice for every interactive command.
 * Its dynamic binding is created once during interactive-system startup, so
 * keep the binding identity instead of re-discovering it through the general
 * environment API on every keypress.  The cache is deliberately local to
 * this command-loop contract: normal Lisp variable mutation still goes
 * through the ordinary binding and remains observable immediately. */
static LispBindingCache current_interactive_proc_binding;
static uint64_t interactive_proc_fast_write_count;
static uint64_t interactive_dispatch_name_cache_hits;

void lisp_reset_interactive_hotpath_profile(void) {
  interactive_proc_fast_write_count = 0;
  interactive_dispatch_name_cache_hits = 0;
}

uint64_t lisp_interactive_proc_fast_writes(void) {
  return interactive_proc_fast_write_count;
}

uint64_t lisp_interactive_dispatch_name_cache_hits(void) {
  return interactive_dispatch_name_cache_hits;
}

static void set_current_interactive_proc(Lisp value) {
  if (current_interactive_proc_binding.binding)
    interactive_proc_fast_write_count++;
  lisp_c_define_cached(&current_interactive_proc_binding,
                       "current-interactive-proc", lisp_own(value));
}

static Lisp lisp_called_interactively_p(void) {
  Lisp variable = lisp_c_lookup("current-interactive-proc");
  Lisp proc = lisp_variable_ref(variable);
  bool active = lisp_is_true(lisp_procedure_p(proc));
  lisp_drop(&proc);
  lisp_drop(&variable);
  return lisp_from_bool(active);
}

static Lisp apply_to_computed_arguments(Lisp proc, Lisp compute) {
  Lisp arguments = lisp_call_0(compute);
  ApplyData data = {.proc = proc, .args = arguments};
  Lisp result = apply_body(&data);
  lisp_drop(&arguments);
  return result;
}

static Lisp call_interactively_with_name(Lisp proc, const char *command_name) {
  if (!lisp_is_true(lisp_procedure_p(proc)))
    return LISP_NIL;

  if (command_name)
    interactive_dispatch_name_cache_hits++;
  bool canonical_owned = false;
  Lisp effective =
      canonical_command_with_name(proc, command_name, &canonical_owned);

  char *own_name = command_name ? NULL : lisp_proc_name(effective);
  const char *name = command_name && *command_name ? command_name : own_name;
  GlemaxMonadDefinitionInfo definition;
  prefix_arg_for_call =
      name && lisp_is_host_primitive(name) &&
      !(glemax_monad_image_definition_info(lisp_monad_image(), name,
                                           &definition) &&
        definition.has_source);
  free(own_name);
  Lisp result = LISP_UNSPECIFIED;
  LISP_PROTECT(
      interactive_frame,
      {
        set_current_interactive_proc(effective);
        Lisp spec_val =
            lisp_procedure_property(effective, sym_interactive_spec);
        if (lisp_is_false(spec_val)) {
          // No interactive spec — call with no args
          result = interactive_arguments_as_list(effective)
                       ? lisp_call_1(effective, LISP_NIL)
                       : lisp_call_0(effective);
        } else if (lisp_is_string(spec_val)) {
          char *spec = lisp_to_locale_string(spec_val);
          /* An empty interactive spec means “call with no arguments”; it
           * differs from a non-empty spec whose minibuffer read was
           * cancelled. */
          if (!spec || *spec == '\0') {
            result = interactive_arguments_as_list(effective)
                         ? lisp_call_1(effective, LISP_NIL)
                         : lisp_call_0(effective);
          } else {
            Lisp args = read_interactive_args(spec);
            if (!lisp_is_false(args) && !lisp_is_null(args)) {
              ApplyData data;
              data.proc = effective;
              data.args = args;
              result = apply_body(&data);
            }
            lisp_drop(&args);
          }
          free(spec);
        } else if (lisp_is_procedure(spec_val)) {
          /* (interactive EXPRESSION): its value is the argument list. */
          result = apply_to_computed_arguments(effective, spec_val);
        } else {
          result = lisp_call_0(effective);
        }
        lisp_drop(&spec_val);
        set_current_interactive_proc(LISP_NIL);
        if (canonical_owned)
          lisp_drop(&effective);
      },
      {
        set_current_interactive_proc(LISP_NIL);
        if (canonical_owned)
          lisp_drop(&effective);
        if (lisp_protected_top)
          longjmp(lisp_protected_top->target, 1);
        abort();
      });
  return result;
}

Lisp call_interactively(Lisp proc) {
  Lisp result = LISP_UNSPECIFIED;
  lisp_clear_call_arity_diagnostic();
  LISP_PROTECT(
      command_frame, { result = call_interactively_with_name(proc, NULL); },
      {
        char *error_text = lisp_take_error();
        char *name = lisp_proc_name(proc);
        report_interactive_command_error(name, error_text,
                                         "interactive invocation");
        free(name);
        free(error_text);
        result = LISP_UNSPECIFIED;
      });
  return result;
}

static Lisp lisp_call_interactively(Lisp proc) {
  return call_interactively(proc);
}

static Lisp lisp_interactive(Lisp spec) {
  (void)spec;
  return LISP_UNSPECIFIED;
}

static Lisp lisp_interactive_form(Lisp proc) {
  bool symbol_owned = false;
  if (lisp_is_symbol(proc)) {
    bool found = false;
    Lisp resolved = lisp_lookup(lisp_symbol_name(proc), &found);
    if (!found) {
      lisp_drop(&resolved);
      return LISP_NIL;
    }
    proc = resolved;
    symbol_owned = true;
  }
  if (!lisp_is_true(lisp_procedure_p(proc))) {
    if (symbol_owned)
      lisp_drop(&proc);
    return LISP_NIL;
  }
  bool owned = false;
  Lisp effective = canonical_command(proc, &owned);
  Lisp result = lisp_procedure_property(effective, sym_interactive_spec);
  if (owned)
    lisp_drop(&effective);
  if (symbol_owned)
    lisp_drop(&proc);
  return result;
}

static Lisp lisp_commandp(Lisp obj) {
  bool symbol_owned = false;
  if (lisp_is_symbol(obj)) {
    bool found = false;
    Lisp resolved = lisp_lookup(lisp_symbol_name(obj), &found);
    if (!found) {
      lisp_drop(&resolved);
      return LISP_NIL;
    }
    obj = resolved;
    symbol_owned = true;
  }
  if (!lisp_is_true(lisp_procedure_p(obj))) {
    if (symbol_owned)
      lisp_drop(&obj);
    return LISP_NIL;
  }
  bool owned = false;
  Lisp effective = canonical_command(obj, &owned);
  Lisp spec = lisp_procedure_property(effective, sym_interactive_spec);
  if (owned)
    lisp_drop(&effective);
  Lisp result =
      lisp_is_string(spec) || lisp_is_procedure(spec) ? LISP_T : LISP_NIL;
  lisp_drop(&spec);
  if (symbol_owned)
    lisp_drop(&obj);
  return result;
}

static Lisp lisp_command_names_primitive(void) { return lisp_command_names(); }

typedef struct {
  char **names;
  size_t count;
  size_t capacity;
} VariableNames;

static bool image_function_name_p(const GlemaxMonadImage *image,
                                  const char *name);

static bool variable_symbol_eligible(Lisp symbol) {
  const char *name = lisp_symbol_name(symbol);
  GlemaxMonadImage *image = lisp_monad_image();
  if (lisp_definition_is_function_name(name) ||
      image_function_name_p(image, name))
    return false;

  Lisp module_var = lisp_module_variable(lisp_current_module(), symbol);
  bool bound = lisp_is_true(module_var) &&
               lisp_is_true(lisp_variable_bound_p(module_var));
  Lisp binding_symbol = bound ? module_var : symbol;
  if (!bound) {
    bound = lisp_is_true(lisp_variable_bound_p(symbol));
    binding_symbol = symbol;
  }
  if (bound) {
    Lisp value = lisp_variable_ref(binding_symbol);
    bool is_function = lisp_is_true(lisp_procedure_p(value));
    lisp_drop(&value);
    if (is_function)
      return false;
  }
  Lisp doc =
      lisp_object_property(symbol, lisp_from_locale_symbol("documentation"));
  return bound || default_variable_p(symbol) ||
         local_variable_p(symbol, current_buffer) || lisp_is_string(doc);
}

static void variable_names_add_name(VariableNames *variables, char *name) {
  if (!name)
    return;
  if (variables->count == variables->capacity) {
    size_t next = variables->capacity ? variables->capacity * 2 : 256;
    char **grown = realloc(variables->names, next * sizeof(*grown));
    if (!grown) {
      free(name);
      return;
    }
    variables->names = grown;
    variables->capacity = next;
  }
  variables->names[variables->count++] = name;
}

static void variable_names_add(VariableNames *variables, Lisp symbol) {
  if (!lisp_is_symbol(symbol) || !variable_symbol_eligible(symbol))
    return;
  variable_names_add_name(variables,
                          lisp_to_locale_string(lisp_symbol_to_string(symbol)));
}

static bool image_function_name_p(const GlemaxMonadImage *image,
                                  const char *name) {
  size_t count = glemax_monad_image_function_count(image);
  size_t low = 0, high = count;
  /* MIMG publishes function names in the evaluator's sorted binding order.
   * Binary search keeps the documentation scan O(D log F), rather than
   * comparing every documented name against every function name. */
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    const char *function = glemax_monad_image_function_name(image, middle);
    if (!function)
      return false;
    int order = strcmp(function, name);
    if (order < 0)
      low = middle + 1;
    else
      high = middle;
  }
  const char *function =
      low < count ? glemax_monad_image_function_name(image, low) : NULL;
  return function && strcmp(function, name) == 0;
}

static int variable_name_compare(const void *left, const void *right) {
  return strcasecmp(*(const char *const *)left, *(const char *const *)right);
}

/* Completion candidates are requested on every C-h v invocation, but the
 * definition/documentation tables change only when Lisp is loaded.  Keep the
 * sorted candidate vector rooted and rebuild it only when its inputs (or the
 * selected buffer's local-variable set) change. */
static Lisp variable_completion_cache = NULL;
static bool variable_completion_cache_ready;
static Buffer *variable_completion_cache_buffer;
static uint64_t variable_completion_cache_definitions;
static uint64_t variable_completion_cache_documentation;
static size_t variable_completion_cache_defaults;
static size_t variable_completion_cache_locals;
static uint64_t variable_completion_cache_build_count;

static void replace_help_buffer(Buffer *buffer, const char *text);
static void style_help_token(Buffer *buffer, const char *report,
                             const char *token, int face_id);
static double function_completion_elapsed_ms(struct timespec start,
                                             struct timespec end);

static size_t variable_list_length(Lisp list) {
  size_t count = 0;
  for (Lisp tail = list; lisp_is_pair(tail); tail = lisp_cdr_borrowed(tail))
    count++;
  return count;
}

static Lisp variable_completion_names(void) {
  bool profile = getenv("GLEMAX_PROFILE_VARIABLE_COMPLETION") != NULL;
  struct timespec profile_start = {0}, profile_end = {0}, profile_mark = {0};
  double definitions_ms = 0.0, documentation_ms = 0.0;
  double defaults_ms = 0.0, locals_ms = 0.0, sort_build_ms = 0.0;
  double definition_generation_ms = 0.0, image_generation_ms = 0.0;
  double indexes_ms = 0.0;
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_mark);
  Lisp defaults = buffer_default_variables();
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    defaults_ms = function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  Lisp locals = buffer_local_variables(current_buffer);
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    locals_ms = function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  uint64_t definitions = lisp_definition_generation();
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    definition_generation_ms =
        function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  GlemaxMonadImage *image = lisp_monad_image();
  uint64_t documentation = glemax_monad_image_documentation_generation(image);
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    image_generation_ms =
        function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  size_t definition_count = lisp_definition_count();
  size_t documentation_count = glemax_monad_image_documentation_count(image);
  size_t image_variable_count = glemax_monad_image_variable_count(image);
  size_t default_count = variable_list_length(defaults);
  size_t local_count = variable_list_length(locals);
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    indexes_ms = function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }

  if (variable_completion_cache_ready &&
      variable_completion_cache_buffer == current_buffer &&
      variable_completion_cache_definitions == definitions &&
      variable_completion_cache_documentation == documentation &&
      variable_completion_cache_defaults == default_count &&
      variable_completion_cache_locals == local_count) {
    lisp_drop(&defaults);
    lisp_drop(&locals);
    if (profile) {
      clock_gettime(CLOCK_MONOTONIC, &profile_end);
      fprintf(stderr, "C-h v profile: warm cache %.3f ms\n",
              function_completion_elapsed_ms(profile_start, profile_end));
    }
    return lisp_own(variable_completion_cache);
  }

  VariableNames variables = {0};
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_mark);
  /* The Monad image has no legacy module-obarray.  The definition index is
   * the authoritative list of names published by the editor/runtime. */
  for (size_t i = 0; i < definition_count; i++) {
    const char *name = lisp_definition_name(i);
    if (name) {
      Lisp symbol = lisp_from_locale_symbol(name);
      variable_names_add(&variables, symbol);
      lisp_drop(&symbol);
    }
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    definitions_ms = function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  for (size_t i = 0; i < documentation_count; ++i) {
    const char *name = glemax_monad_image_documentation_name(image, i);
    /* The image documentation index also contains function docs.  Its
     * function index lets us avoid several live-object lookups per name;
     * explicit local/default variables are added below regardless. */
    if (!name || lisp_definition_is_function_name(name) ||
        image_function_name_p(image, name))
      continue;
    variable_names_add_name(&variables, strdup(name));
  }
  for (size_t i = 0; i < image_variable_count; i++) {
    const char *name = glemax_monad_image_variable_name(image, i);
    if (name && !(name[0] == '_' && name[1] == '_'))
      variable_names_add_name(&variables, strdup(name));
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    documentation_ms =
        function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  for (Lisp tail = defaults; lisp_is_pair(tail); tail = lisp_cdr_borrowed(tail))
    variable_names_add(&variables, lisp_car(tail));
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    defaults_ms += function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }
  for (Lisp tail = locals; lisp_is_pair(tail); tail = lisp_cdr_borrowed(tail)) {
    Lisp binding = lisp_car(tail);
    if (lisp_is_pair(binding))
      variable_names_add(&variables, lisp_car(binding));
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    locals_ms += function_completion_elapsed_ms(profile_mark, profile_end);
    profile_mark = profile_end;
  }

  qsort(variables.names, variables.count, sizeof(*variables.names),
        variable_name_compare);
  Lisp result = LISP_NIL;
  for (size_t i = variables.count; i > 0; i--) {
    if (i < variables.count &&
        strcmp(variables.names[i], variables.names[i - 1]) == 0)
      continue;
    result = lisp_cons(lisp_from_locale_symbol(variables.names[i - 1]), result);
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    sort_build_ms = function_completion_elapsed_ms(profile_mark, profile_end);
  }
  for (size_t i = 0; i < variables.count; i++)
    free(variables.names[i]);
  free(variables.names);
  lisp_drop(&defaults);
  lisp_drop(&locals);

  if (variable_completion_cache_ready && variable_completion_cache != LISP_NIL)
    lisp_gc_unprotect_object(variable_completion_cache);
  variable_completion_cache = result;
  if (variable_completion_cache != LISP_NIL)
    lisp_gc_protect_object(variable_completion_cache);
  variable_completion_cache_ready = true;
  variable_completion_cache_buffer = current_buffer;
  variable_completion_cache_definitions = definitions;
  variable_completion_cache_documentation = documentation;
  variable_completion_cache_defaults = default_count;
  variable_completion_cache_locals = local_count;
  variable_completion_cache_build_count++;
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_end);
    fprintf(stderr,
            "C-h v profile: miss total=%.3f ms definition-generation=%.3f "
            "image-generation=%.3f indexes=%.3f scan-definitions=%.3f "
            "scan-documentation=%.3f defaults=%.3f locals=%.3f "
            "sort-list=%.3f definitions=%zu "
            "documentation=%zu defaults=%zu locals=%zu candidates=%zu\n",
            function_completion_elapsed_ms(profile_start, profile_end),
            definition_generation_ms, image_generation_ms, indexes_ms,
            definitions_ms, documentation_ms, defaults_ms, locals_ms,
            sort_build_ms, definition_count, documentation_count, default_count,
            local_count, variables.count);
  }
  return lisp_own(variable_completion_cache);
}

static Lisp lisp_variable_completion_cache_builds(void) {
  return lisp_from_uintptr_t(variable_completion_cache_build_count);
}

static Lisp function_completion_cache = NULL;
static bool function_completion_cache_ready;
static uint64_t function_completion_cache_definitions;
static uint64_t function_completion_cache_documentation;
static size_t function_completion_cache_functions;
static uint64_t function_completion_cache_build_count;

static double function_completion_elapsed_ms(struct timespec start,
                                             struct timespec end) {
  return (double)(end.tv_sec - start.tv_sec) * 1000.0 +
         (double)(end.tv_nsec - start.tv_nsec) / 1000000.0;
}

static bool function_names_add(VariableNames *functions, const char *name) {
  if (!name || !*name || (name[0] == '_' && name[1] == '_'))
    return true;
  if (functions->count == functions->capacity) {
    size_t next = functions->capacity ? functions->capacity * 2 : 256;
    char **grown = realloc(functions->names, next * sizeof(*grown));
    if (!grown)
      return false;
    functions->names = grown;
    functions->capacity = next;
  }
  char *copy = strdup(name);
  if (!copy)
    return false;
  functions->names[functions->count++] = copy;
  return true;
}

static Lisp function_completion_names(void) {
  VariableNames functions = {0};
  GlemaxMonadImage *image = lisp_monad_image();
  bool profile = getenv("GLEMAX_PROFILE_FUNCTION_COMPLETION") != NULL;
  struct timespec profile_start = {0}, profile_mark = {0}, profile_now = {0};
  double generation_ms = 0.0, definition_ms = 0.0, documentation_ms = 0.0;
  double sort_ms = 0.0, lookup_build_ms = 0.0;
  if (profile)
    clock_gettime(CLOCK_MONOTONIC, &profile_start);
  uint64_t definitions = lisp_definition_generation();
  uint64_t documentation = glemax_monad_image_documentation_generation(image);
  size_t image_function_count = glemax_monad_image_function_count(image);
  if (function_completion_cache_ready &&
      function_completion_cache_functions == image_function_count &&
      function_completion_cache_definitions == definitions &&
      function_completion_cache_documentation == documentation) {
    if (profile) {
      clock_gettime(CLOCK_MONOTONIC, &profile_now);
      fprintf(stderr, "C-h f profile: warm cache %.3f ms\n",
              function_completion_elapsed_ms(profile_start, profile_now));
    }
    return lisp_own(function_completion_cache);
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_mark);
    generation_ms = function_completion_elapsed_ms(profile_start, profile_mark);
  }

  /* Native definitions and live image functions are each indexed in O(1).
   * Merge callable names directly, then sort/unique once.  The former
   * lisp_lookup pass performed a full image binding scan for misses, once
   * per candidate, dominating first-use completion time. */
  size_t definition_count = lisp_definition_count();
  for (size_t i = 0; i < definition_count; i++)
    if (lisp_definition_is_function_name(lisp_definition_name(i)) &&
        !function_names_add(&functions, lisp_definition_name(i)))
      goto allocation_failure;
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    definition_ms = function_completion_elapsed_ms(profile_mark, profile_now);
    profile_mark = profile_now;
  }
  for (size_t i = 0; i < image_function_count; i++)
    if (!function_names_add(&functions,
                            glemax_monad_image_function_name(image, i)))
      goto allocation_failure;
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    documentation_ms =
        function_completion_elapsed_ms(profile_mark, profile_now);
    profile_mark = profile_now;
  }
  if (functions.count > 1)
    qsort(functions.names, functions.count, sizeof(*functions.names),
          variable_name_compare);
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    sort_ms = function_completion_elapsed_ms(profile_mark, profile_now);
    profile_mark = profile_now;
  }
  Lisp result = LISP_NIL;
  size_t unique_names = 0;
  for (size_t i = functions.count; i > 0; i--) {
    const char *name = functions.names[i - 1];
    if (i < functions.count && strcmp(functions.names[i], name) == 0)
      continue;
    unique_names++;
    Lisp symbol = lisp_from_locale_symbol(name);
    Lisp next = lisp_cons(symbol, result);
    lisp_drop(&symbol);
    lisp_drop(&result);
    result = next;
  }
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    lookup_build_ms = function_completion_elapsed_ms(profile_mark, profile_now);
  }
  for (size_t i = 0; i < functions.count; i++)
    free(functions.names[i]);
  free(functions.names);
  if (function_completion_cache_ready &&
      function_completion_cache != LISP_NIL) {
    lisp_gc_unprotect_object(function_completion_cache);
    lisp_drop(&function_completion_cache);
  }
  function_completion_cache = result;
  if (function_completion_cache != LISP_NIL)
    lisp_gc_protect_object(function_completion_cache);
  function_completion_cache_ready = true;
  function_completion_cache_definitions = definitions;
  function_completion_cache_documentation = documentation;
  function_completion_cache_functions = image_function_count;
  function_completion_cache_build_count++;
  if (profile) {
    clock_gettime(CLOCK_MONOTONIC, &profile_now);
    fprintf(stderr,
            "C-h f profile: miss total=%.3f ms generation=%.3f ms "
            "definitions=%.3f ms documentation=%.3f ms sort=%.3f ms "
            "list-build=%.3f ms indexed-definitions=%zu image-functions=%zu "
            "unique=%zu\n",
            function_completion_elapsed_ms(profile_start, profile_now),
            generation_ms, definition_ms, documentation_ms, sort_ms,
            lookup_build_ms, definition_count, image_function_count,
            unique_names);
  }
  return lisp_own(function_completion_cache);

allocation_failure:
  for (size_t i = 0; i < functions.count; i++)
    free(functions.names[i]);
  free(functions.names);
  return LISP_NIL;
}

static Lisp lisp_find_function_completion_candidates(void) {
  return function_completion_names();
}

static Lisp lisp_find_variable_completion_candidates(void) {
  return variable_completion_names();
}

static Lisp lisp_function_completion_cache_builds(void) {
  return lisp_from_uintptr_t(function_completion_cache_build_count);
}

static void report_append(char **text, size_t *length, size_t *capacity,
                          const char *format, ...) {
  va_list args;
  va_start(args, format);
  va_list copy;
  va_copy(copy, args);
  int needed = vsnprintf(NULL, 0, format, copy);
  va_end(copy);
  if (needed < 0) {
    va_end(args);
    return;
  }
  size_t required = *length + (size_t)needed + 1;
  if (required > *capacity) {
    size_t next = *capacity ? *capacity * 2 : 1024;
    while (next < required)
      next *= 2;
    char *grown = realloc(*text, next);
    if (!grown) {
      va_end(args);
      return;
    }
    *text = grown;
    *capacity = next;
  }
  vsnprintf(*text + *length, *capacity - *length, format, args);
  *length += (size_t)needed;
  va_end(args);
}

/* Type search is intentionally a signature-fragment search: users can enter
 * a concrete type such as `Buffer -> Buffer` or a constructor such as
 * `Buffer`. Ignore whitespace so formatting in inferred signatures does not
 * affect results. */
static bool type_signature_contains(const char *signature, const char *query) {
  if (!signature || !query)
    return false;
  while (isspace((unsigned char)*query))
    query++;
  if (!*query)
    return false;

  for (const char *start = signature; *start; start++) {
    const char *left = start;
    const char *right = query;
    while (*left && *right) {
      if (isspace((unsigned char)*left)) {
        left++;
        continue;
      }
      if (isspace((unsigned char)*right)) {
        right++;
        continue;
      }
      if (*left != *right)
        break;
      left++;
      right++;
    }
    while (isspace((unsigned char)*right))
      right++;
    if (!*right)
      return true;
  }
  return false;
}

static Lisp lisp_function_type_search_candidates(void) {
  GlemaxMonadImage *image = lisp_monad_image();
  size_t count = glemax_monad_image_type_name_count(image);
  Lisp result = lisp_own(LISP_NIL);
  for (size_t i = count; i > 0; i--) {
    const char *name = glemax_monad_image_type_name(image, i - 1);
    if (!name)
      continue;
    Lisp candidate = lisp_from_locale_string(name);
    Lisp next = lisp_cons(candidate, result);
    lisp_drop(&candidate);
    lisp_drop(&result);
    result = next;
  }
  return result;
}

static Lisp lisp_function_type_search_results(Lisp query_arg) {
  if (!lisp_is_string(query_arg))
    lisp_wrong_type_arg("%function-type-search-results", 1, query_arg);
  char *query = lisp_to_locale_string(query_arg);
  if (!query)
    lisp_errorf("%function-type-search-results", "out of memory");

  Lisp functions = function_completion_names();
  Lisp reversed = lisp_own(LISP_NIL);
  Lisp cursor = lisp_own(functions);
  GlemaxMonadImage *image = lisp_monad_image();
  while (lisp_is_pair(cursor)) {
    Lisp symbol = lisp_car(cursor);
    const char *name = lisp_symbol_name(symbol);
    GlemaxMonadDefinitionInfo info = {0};
    if (name && glemax_monad_image_definition_info(image, name, &info) &&
        info.type_signature[0] &&
        type_signature_contains(info.type_signature, query)) {
      Lisp function_name = lisp_from_locale_string(name);
      Lisp signature = lisp_from_locale_string(info.type_signature);
      Lisp row = lisp_cons(function_name, signature);
      Lisp next = lisp_cons(row, reversed);
      lisp_drop(&function_name);
      lisp_drop(&signature);
      lisp_drop(&row);
      lisp_drop(&reversed);
      reversed = next;
    }
    lisp_drop(&symbol);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  lisp_drop(&cursor);
  lisp_drop(&functions);
  free(query);
  Lisp result = lisp_reverse(reversed);
  lisp_drop(&reversed);
  return result;
}

static char *help_last_described_symbol;

static void help_remember_described_symbol(const char *name) {
  char *copy = name ? strdup(name) : NULL;
  free(help_last_described_symbol);
  help_last_described_symbol = copy;
}

static char *help_read_definition_source(const char *path, uint32_t line) {
  if (!path || !*path || !line)
    return NULL;
  FILE *file = fopen(path, "r");
  if (!file)
    return NULL;

  char *line_text = NULL;
  size_t line_capacity = 0;
  ssize_t line_length;
  uint32_t current_line = 1;
  while (current_line < line &&
         (line_length = getline(&line_text, &line_capacity, file)) >= 0) {
    (void)line_length;
    current_line++;
  }
  line_length = getline(&line_text, &line_capacity, file);
  if (line_length < 0) {
    free(line_text);
    fclose(file);
    return NULL;
  }

  size_t capacity = (size_t)line_length + 1;
  size_t length = 0;
  char *source = malloc(capacity);
  if (!source) {
    free(line_text);
    fclose(file);
    return NULL;
  }
  size_t offset = 0;
  while (offset < (size_t)line_length &&
         isspace((unsigned char)line_text[offset]))
    offset++;

  int depth = 0;
  int block_comment_depth = 0;
  bool started = false, in_string = false, escaped = false;
  int character_literal_state = 0;
  bool line_comment = false;
  bool complete = false;
  do {
    for (size_t i = offset; i < (size_t)line_length; i++) {
      char ch = line_text[i];
      char next = i + 1 < (size_t)line_length ? line_text[i + 1] : '\0';
      if (!started) {
        if (isspace((unsigned char)ch))
          continue;
        if (ch != '(' && ch != '[' && ch != '{')
          goto done;
        started = true;
        depth = 1;
      } else if (line_comment) {
        if (ch == '\n')
          line_comment = false;
      } else if (character_literal_state) {
        character_literal_state--;
      } else if (block_comment_depth) {
        if (ch == '#' && next == '|') {
          block_comment_depth++;
        } else if (ch == '|' && next == '#') {
          block_comment_depth--;
        }
      } else if (in_string) {
        if (escaped)
          escaped = false;
        else if (ch == '\\')
          escaped = true;
        else if (ch == '"')
          in_string = false;
      } else if (ch == '#' && next == '|') {
        block_comment_depth = 1;
        i++;
      } else if (ch == ';') {
        line_comment = true;
      } else if (ch == '"') {
        in_string = true;
      } else if (ch == '#' && next == '\\') {
        /* Skip a single-character literal such as #\\) so its
         * delimiter is not mistaken for source structure. */
        character_literal_state = 2;
      } else if (ch == '(' || ch == '[' || ch == '{') {
        depth++;
      } else if (ch == ')' || ch == ']' || ch == '}') {
        depth--;
      }

      if (length + 2 > capacity) {
        size_t grown_capacity = capacity * 2;
        char *grown = realloc(source, grown_capacity);
        if (!grown)
          goto done;
        source = grown;
        capacity = grown_capacity;
      }
      source[length++] = ch;
      if (started && depth == 0) {
        complete = true;
        break;
      }
    }
    if (complete)
      break;
    if (!started || line_comment)
      line_comment = false;
    offset = 0;
    line_length = getline(&line_text, &line_capacity, file);
  } while (line_length >= 0);

done:
  free(line_text);
  fclose(file);
  if (!complete) {
    free(source);
    return NULL;
  }
  source[length] = '\0';
  return source;
}

static void describe_function_report(const char *name, Lisp procedure) {
  help_remember_described_symbol(name);
  char *doc = NULL;
  Lisp documentation = lisp_procedure_property(
      procedure, lisp_from_utf8_symbol("documentation"));
  if (lisp_is_string(documentation))
    doc = lisp_to_locale_string(documentation);
  if (!doc)
    doc = strdup("Not documented.");

  char *interactive = NULL;
  Lisp spec = lisp_procedure_property(
      procedure, lisp_from_utf8_symbol("interactive-spec"));
  if (lisp_is_string(spec))
    interactive = lisp_to_locale_string(spec);
  bool command = interactive != NULL;

  const char *procedure_name = NULL;
  size_t minimum = 0, maximum = 0;
  monad_error_t error = {0};
  (void)monad_value_procedure_info(procedure, &procedure_name, &minimum,
                                   &maximum, &error);
  if (!procedure_name || !*procedure_name)
    procedure_name = name;

  char signature[512];
  if (maximum == 0 && minimum == 0)
    snprintf(signature, sizeof(signature), "(%s)", procedure_name);
  else if (maximum == SIZE_MAX)
    snprintf(signature, sizeof(signature),
             minimum ? "(%s ARG... &rest ARGS)" : "(%s &rest ARGS)",
             procedure_name);
  else if (minimum == maximum)
    snprintf(signature, sizeof(signature), "(%s %s)", procedure_name,
             minimum == 1 ? "ARG" : "ARGS");
  else
    snprintf(signature, sizeof(signature), "(%s ARG...)", procedure_name);

  GlemaxMonadDefinitionInfo definition_info = {0};
  if (glemax_monad_image_definition_info(lisp_monad_image(), name,
                                         &definition_info) &&
      definition_info.has_signature)
    snprintf(signature, sizeof(signature), "%s", definition_info.signature);
  char *definition_source =
      definition_info.has_source
          ? help_read_definition_source(definition_info.source_name,
                                        definition_info.line)
          : NULL;

  char *report = NULL;
  size_t length = 0, capacity = 0;
  report_append(&report, &length, &capacity, "%s is %sfunction\n\n", name,
                command ? "an interactive " : "a ");
  report_append(&report, &length, &capacity, "Signature\n%s\n\n", signature);
  report_append(&report, &length, &capacity, "Inferred Type\n%s\n\n",
                definition_info.type_signature[0]
                    ? definition_info.type_signature
                    : "? (not inferred)");
  report_append(&report, &length, &capacity, "Documentation\n%s\n\n", doc);
  if (command) {
    report_append(&report, &length, &capacity, "Interactive Spec\n%s\n\n",
                  interactive);
    report_append(&report, &length, &capacity, "Key Bindings\n");
    bool found_key = false;
    for (size_t i = 0; i < keymap.count; i++) {
      KeyChordBinding *binding = &keymap.bindings[i];
      if (binding->command_name && strcmp(binding->command_name, name) == 0) {
        report_append(&report, &length, &capacity, "%s\n",
                      binding->notation ? binding->notation : "(unnamed)");
        found_key = true;
      }
    }
    if (!found_key)
      report_append(&report, &length, &capacity, "Not currently bound.\n");
    report_append(&report, &length, &capacity, "\n");
  }
  if (definition_info.has_source)
    report_append(&report, &length, &capacity,
                  "Source Code\n%s:%u:%u\n"
                  "Use `help-find-source' to visit this definition.\n\n"
                  "Definition Source\n"
                  "Current file form; edits since loading can make it differ "
                  "from the live definition:\n%s\n\n",
                  definition_info.source_name, definition_info.line,
                  definition_info.column,
                  definition_source
                      ? definition_source
                      : "Source form unavailable in the current file.");
  else
    report_append(
        &report, &length, &capacity,
        "Source Code\n"
        "Source location unavailable for the current definition.\n\n");
  report_append(&report, &length, &capacity, "Symbol Properties\n");
  if (interactive)
    report_append(&report, &length, &capacity, "interactive-spec\n  %s\n",
                  interactive);
  report_append(&report, &length, &capacity, "documentation\n  %s\n", doc);

  Buffer *help = get_buffer("*Help*");
  if (!help)
    help = buffer_create("*Help*");
  if (help) {
    replace_help_buffer(help, report ? report : "");
    int heading_face = face_id_from_name("helpful-heading");
    const char *headings[] = {"Signature\n",        "Inferred Type\n",
                              "Documentation\n",    "Key Bindings\n",
                              "Source Code\n",      "Definition Source\n",
                              "Symbol Properties\n"};
    for (size_t i = 0; i < sizeof(headings) / sizeof(headings[0]); i++)
      style_help_token(help, report, headings[i], heading_face);
    if (definition_info.has_source) {
      char source_location[1200];
      snprintf(source_location, sizeof(source_location), "%s:%u:%u",
               definition_info.source_name, definition_info.line,
               definition_info.column);
      style_help_source_link(help, report, source_location);
    }
    if (!batch_mode)
      display_buffer(help);
  }
  free(report);
  free(definition_source);
  free(doc);
  free(interactive);
  lisp_drop(&documentation);
  lisp_drop(&spec);
}

static Lisp lisp_describe_function_by_name(Lisp name_arg) {
  if (!lisp_is_string(name_arg))
    lisp_wrong_type_arg("%describe-function-by-name", 1, name_arg);
  char *name = lisp_to_locale_string(name_arg);
  if (!name)
    lisp_errorf("%describe-function-by-name", "out of memory");
  bool bound = false;
  Lisp procedure = lisp_lookup(name, &bound);
  if (!bound || !lisp_is_true(lisp_procedure_p(procedure))) {
    message("%s is not defined as a function", name);
    lisp_drop(&procedure);
    free(name);
    return LISP_UNSPECIFIED;
  }
  describe_function_report(name, procedure);
  lisp_drop(&procedure);
  free(name);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_helpful_describe_procedure(Lisp procedure) {
  if (!lisp_is_true(lisp_procedure_p(procedure)))
    lisp_wrong_type_arg("%helpful-describe-procedure", 1, procedure);

  char *name = NULL;
  Lisp procedure_name = lisp_procedure_name(procedure);
  if (lisp_is_symbol(procedure_name)) {
    Lisp name_string = lisp_symbol_to_string(procedure_name);
    name = lisp_to_locale_string(name_string);
    lisp_drop(&name_string);
  } else if (lisp_is_string(procedure_name)) {
    name = lisp_to_locale_string(procedure_name);
  }
  lisp_drop(&procedure_name);

  if (!name || !*name) {
    free(name);
    name = NULL;
    Lisp property =
        lisp_procedure_property(procedure, lisp_from_utf8_symbol("name"));
    if (lisp_is_symbol(property)) {
      Lisp name_string = lisp_symbol_to_string(property);
      name = lisp_to_locale_string(name_string);
      lisp_drop(&name_string);
    } else if (lisp_is_string(property)) {
      name = lisp_to_locale_string(property);
    }
    lisp_drop(&property);
  }
  if (!name || !*name) {
    free(name);
    name = NULL;
    Lisp property = lisp_procedure_property(
        procedure, lisp_from_utf8_symbol("glemax-name"));
    if (lisp_is_symbol(property)) {
      Lisp name_string = lisp_symbol_to_string(property);
      name = lisp_to_locale_string(name_string);
      lisp_drop(&name_string);
    } else if (lisp_is_string(property)) {
      name = lisp_to_locale_string(property);
    }
    lisp_drop(&property);
  }
  if (!name || !*name) {
    free(name);
    message("The key is bound to an unnamed command");
    return LISP_UNSPECIFIED;
  }
  describe_function_report(name, procedure);
  free(name);
  return LISP_UNSPECIFIED;
}

void describe_function(void) {
  Lisp candidates = function_completion_names();
  char *name = read_from_minibuffer_with_completion_display(
      "Describe function: ", NULL, candidates, LISP_NIL,
      lisp_from_utf8_symbol("function-name-history"),
      MINIBUFFER_COMPLETION_FUNCTION_MARGINALIA);
  lisp_drop(&candidates);
  if (!name || !*name) {
    free(name);
    return;
  }
  bool bound = false;
  Lisp procedure = lisp_lookup(name, &bound);
  if (!bound || !lisp_is_true(lisp_procedure_p(procedure))) {
    message("%s is not defined as a function", name);
    free(name);
    lisp_drop(&procedure);
    return;
  }
  describe_function_report(name, procedure);
  free(name);
  lisp_drop(&procedure);
}

static Lisp lisp_describe_function(void) {
  describe_function();
  return LISP_UNSPECIFIED;
}

static const char *lisp_describe_function_doc =
    "Display the full documentation and current definition of a function."
    " Interactively, read the function name with completion.";

static Lisp described_variable_value(Lisp symbol, bool *bound) {
  Lisp module_var = lisp_module_variable(lisp_current_module(), symbol);
  if (lisp_is_true(module_var) &&
      lisp_is_true(lisp_variable_bound_p(module_var))) {
    *bound = true;
    if (current_buffer && local_variable_if_set_p(symbol, current_buffer))
      return buffer_local_value(symbol, current_buffer);
    return lisp_variable_ref(module_var);
  }
  /* A Monad image definition is a live dynamic binding rather than a
   * member of the retired module-obarray.  Helpful/describe-variable must
   * see that same binding or migrated definitions appear void. */
  bool image_bound = false;
  Lisp image_value = NULL;
  image_bound = glemax_monad_image_binding_value(
      lisp_monad_image(), lisp_symbol_name(symbol), &image_value);
  if (!image_bound)
    image_value = lisp_lookup(lisp_symbol_name(symbol), &image_bound);
  if (image_bound) {
    *bound = true;
    if (current_buffer && local_variable_if_set_p(symbol, current_buffer)) {
      lisp_drop(&image_value);
      return buffer_local_value(symbol, current_buffer);
    }
    return image_value;
  }
  lisp_drop(&image_value);
  if (current_buffer && (local_variable_p(symbol, current_buffer) ||
                         default_variable_p(symbol))) {
    *bound = true;
    return buffer_local_value(symbol, current_buffer);
  }
  *bound = false;
  return LISP_NIL;
}

static char *describe_scheme_value(Lisp value) {
  if (lisp_is_false(value))
    return strdup("nil");
  if (lisp_is_eq(value, LISP_T))
    return strdup("t");
  Lisp port = lisp_open_output_string();
  lisp_write(value, port);
  return lisp_to_locale_string(lisp_get_output_string(port));
}

static void replace_help_buffer(Buffer *buffer, const char *text) {
  size_t old_length = rope_char_length(buffer->rope);
  clear_text_properties(buffer);
  if (old_length)
    buffer->rope = rope_delete_chars(buffer->rope, 0, old_length);
  if (text && *text)
    buffer->rope = rope_insert_chars(buffer->rope, 0, text, strlen(text));
  buffer->pt = 0;
  buffer->modified = false;
  buffer->read_only = true;
  Buffer *saved = current_buffer;
  current_buffer = buffer;
  /* Match backtrace-mode setup: report construction can happen while
   * unwinding an error, so install the published mode state directly rather
   * than re-entering the live image or running mode hooks. */
  Lisp major_mode = lisp_from_locale_symbol("major-mode");
  Lisp mode_name = lisp_from_locale_symbol("helpful-mode");
  Lisp assigned = buffer_set(major_mode, mode_name, buffer);
  lisp_drop(&assigned);
  lisp_drop(&major_mode);
  lisp_drop(&mode_name);
  Lisp mode_label_symbol = lisp_from_locale_symbol("mode-name");
  Lisp mode_label = lisp_from_utf8_string("Help");
  assigned = buffer_set(mode_label_symbol, mode_label, buffer);
  lisp_drop(&assigned);
  lisp_drop(&mode_label_symbol);
  lisp_drop(&mode_label);
  Lisp map = lisp_lookup("helpful-mode-map", NULL);
  if (!lisp_is_true(map) || lisp_nil_p(map)) {
    lisp_drop(&map);
    map = lisp_lookup("special-mode-map", NULL);
  }
  if (!lisp_is_false(map) && !lisp_nil_p(map))
    use_local_map(lisp_to_keymap(map), buffer);
  lisp_drop(&map);
  current_buffer = saved;
}

static void style_help_report_headings(Buffer *buffer, const char *report);

static Lisp lisp_help_display_report(Lisp text) {
  if (!lisp_is_string(text))
    lisp_wrong_type_arg("help-display-report", 1, text);
  char *report = lisp_to_locale_string(text);
  if (!report)
    lisp_errorf("help-display-report", "out of memory");
  Buffer *help = get_buffer("*Help*");
  if (!help)
    help = buffer_create("*Help*");
  if (!help) {
    free(report);
    lisp_errorf("help-display-report", "could not create *Help* buffer");
  }
  replace_help_buffer(help, report);
  style_help_report_headings(help, report);
  if (!batch_mode)
    display_buffer(help);
  free(report);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_buffer_set_read_only(Lisp enabled) {
  if (!current_buffer)
    return LISP_NIL;
  current_buffer->read_only = lisp_is_true(enabled);
  return lisp_bool(current_buffer->read_only);
}

static void style_help_token(Buffer *buffer, const char *report,
                             const char *token, int face_id) {
  const char *match = strstr(report, token);
  if (!match)
    return;
  size_t start_byte = (size_t)(match - report);
  size_t end_byte = start_byte + strlen(token);
  size_t start = rope_byte_to_char(buffer->rope, start_byte);
  size_t end = rope_byte_to_char(buffer->rope, end_byte);
  put_text_property(buffer, start, end, lisp_from_utf8_symbol("face"),
                    lisp_from_int(face_id));
}

static void style_help_report_headings(Buffer *buffer, const char *report) {
  if (!buffer || !buffer->rope || !report)
    return;

  int face_id = face_id_from_name("helpful-heading");
  if (face_id < 0)
    return;

  const char *end = report + strlen(report);
  const char *line = report;
  bool first_line = true;
  while (line < end) {
    const char *line_end = memchr(line, '\n', (size_t)(end - line));
    if (!line_end)
      line_end = end;
    size_t line_length = (size_t)(line_end - line);

    const char *heading = NULL;
    size_t heading_length = 0;
    if (first_line && line_length > 0) {
      heading = line;
      heading_length = line_length;
    } else if (line_length > 0 && line[0] == '\f') {
      heading = line + 1;
      heading_length = line_length - 1;
      if (heading_length == 0 && line_end < end) {
        const char *next = line_end + 1;
        const char *next_end = memchr(next, '\n', (size_t)(end - next));
        if (!next_end)
          next_end = end;
        heading = next;
        heading_length = (size_t)(next_end - next);
      }
    } else if (line_end < end) {
      const char *underline = line_end + 1;
      const char *underline_end =
          memchr(underline, '\n', (size_t)(end - underline));
      if (!underline_end)
        underline_end = end;
      size_t underline_length = (size_t)(underline_end - underline);
      if (underline_length > 0 &&
          (underline[0] == '=' || underline[0] == '-')) {
        char marker = underline[0];
        size_t index = 1;
        while (index < underline_length && underline[index] == marker)
          index++;
        if (index == underline_length) {
          heading = line;
          heading_length = line_length;
        }
      }
    }

    if (heading && heading_length > 0) {
      size_t start_byte = (size_t)(heading - report);
      size_t end_byte = start_byte + heading_length;
      size_t start = rope_byte_to_char(buffer->rope, start_byte);
      size_t finish = rope_byte_to_char(buffer->rope, end_byte);
      put_text_property(buffer, start, finish, lisp_from_utf8_symbol("face"),
                        lisp_from_int(face_id));
    }

    first_line = false;
    line = line_end < end ? line_end + 1 : end;
  }
}

/* Source navigation follows the definition currently shown by the last
 * describe command.  Keep only its symbol name; the live image remains the
 * authority for source metadata and is queried on demand. */
static Lisp lisp_help_find_source(void) {
  if (!help_last_described_symbol || !help_last_described_symbol[0]) {
    message("No function or variable has been described yet");
    return LISP_UNSPECIFIED;
  }

  GlemaxMonadDefinitionInfo info = {0};
  if (!glemax_monad_image_definition_info(lisp_monad_image(),
                                          help_last_described_symbol, &info) ||
      !info.has_source) {
    message("Source location unavailable for %s", help_last_described_symbol);
    return LISP_UNSPECIFIED;
  }

  Lisp find_file = lisp_lookup("find-file", NULL);
  if (!lisp_is_true(lisp_procedure_p(find_file))) {
    lisp_drop(&find_file);
    message("Cannot visit source: find-file is unavailable");
    return LISP_UNSPECIFIED;
  }
  Lisp path = lisp_from_locale_string(info.source_name);
  Lisp result = lisp_call_1(find_file, path);
  lisp_drop(&result);
  lisp_drop(&path);
  lisp_drop(&find_file);

  if (current_buffer && info.line > 0) {
    size_t line = (size_t)info.line - 1;
    size_t start = line_start_for_line(current_buffer, line);
    size_t limit = rope_char_length(current_buffer->rope);
    size_t column = info.column > 0 ? (size_t)info.column - 1 : 0;
    set_point(start + (column < limit - start ? column : limit - start));
    message("Source for %s at %s:%u:%u", help_last_described_symbol,
            info.source_name, info.line, info.column);
  }
  return LISP_UNSPECIFIED;
}

static Lisp lisp_definition_source_location(Lisp name_lisp) {
  char *name = NULL;
  if (lisp_is_string(name_lisp)) {
    name = lisp_to_locale_string(name_lisp);
  } else if (lisp_is_symbol(name_lisp)) {
    Lisp name_string = lisp_symbol_to_string(name_lisp);
    name = lisp_to_locale_string(name_string);
    lisp_drop(&name_string);
  } else if (lisp_is_true(lisp_procedure_p(name_lisp))) {
    Lisp procedure_name = lisp_procedure_name(name_lisp);
    if (lisp_is_symbol(procedure_name)) {
      Lisp name_string = lisp_symbol_to_string(procedure_name);
      name = lisp_to_locale_string(name_string);
      lisp_drop(&name_string);
    } else if (lisp_is_string(procedure_name)) {
      name = lisp_to_locale_string(procedure_name);
    }
    lisp_drop(&procedure_name);
  } else {
    lisp_wrong_type_arg("%definition-source-location", 1, name_lisp);
  }
  if (!name)
    return LISP_NIL;

  GlemaxMonadDefinitionInfo info = {0};
  bool found =
      glemax_monad_image_definition_info(lisp_monad_image(), name, &info);
  Lisp source;
  Lisp line;
  if (found && info.has_source) {
    source = lisp_from_locale_string(info.source_name);
    line = lisp_from_int((int64_t)info.line);
  } else {
    Lisp symbol = lisp_from_locale_symbol(name);
    bool bound = false;
    Lisp procedure = lisp_symbol_value(symbol, &bound);
    lisp_drop(&symbol);
    Lisp file_property = lisp_from_locale_symbol("find-function-source-file");
    Lisp line_property = lisp_from_locale_symbol("find-function-source-line");
    source = bound && lisp_is_procedure(procedure)
                 ? lisp_object_property(procedure, file_property)
                 : lisp_own(LISP_NIL);
    line = bound && lisp_is_procedure(procedure)
               ? lisp_object_property(procedure, line_property)
               : lisp_own(LISP_NIL);
    lisp_drop(&file_property);
    lisp_drop(&line_property);
    lisp_drop(&procedure);
    if (!lisp_is_string(source) || !lisp_is_integer(line)) {
      lisp_drop(&source);
      lisp_drop(&line);
      free(name);
      return LISP_NIL;
    }
  }
  free(name);
  Lisp location = lisp_list2(source, line);
  lisp_drop(&source);
  lisp_drop(&line);
  return location;
}

/* FILENAME as recorded with a definition, which may be relative to where the
 * editor was started or to its source directory. */
static Lisp absolute_source_name(Lisp filename) {
  const char *name = lisp_c_string(filename);
  char path[PATH_MAX];
  if (name[0] == '/' || realpath(name, path))
    return name[0] == '/' ? lisp_own(filename) : lisp_string(path);
  char relative[PATH_MAX];
  if (glemax_monad_image_default_path(relative, sizeof(relative))) {
    char *slash = strrchr(relative, '/');
    size_t used = slash ? (size_t)(slash - relative) + 1 : 0;
    snprintf(relative + used, sizeof(relative) - used, "%s", name);
    if (realpath(relative, path))
      return lisp_string(path);
  }
  return lisp_own(filename);
}

static Lisp lisp_definition_source_buffer_position(Lisp name) {
  Lisp location = lisp_definition_source_location(name);
  if (lisp_nil_p(location))
    return LISP_NIL;

  Lisp recorded = lisp_car(location);
  Lisp filename = absolute_source_name(recorded);
  lisp_drop(&recorded);
  Lisp rest = lisp_cdr(location);
  Lisp line = lisp_car(rest);
  Lisp args[] = {filename};
  Lisp buffer_object = lisp_call_named("find-file-noselect", 1, args);
  Buffer *buffer = lisp_is_buffer_object(buffer_object)
                       ? lisp_to_buffer(buffer_object)
                       : NULL;
  Lisp result = LISP_NIL;
  if (buffer && lisp_is_integer(line)) {
    int64_t one_based_line = lisp_to_int(line);
    size_t line_index = one_based_line > 0 ? (size_t)one_based_line - 1 : 0;
    size_t position = line_start_for_line(buffer, line_index);
    Lisp position_object = lisp_from_int((int64_t)position);
    result = lisp_cons(buffer_object, position_object);
    lisp_drop(&position_object);
  }

  lisp_drop(&buffer_object);
  lisp_drop(&filename);
  lisp_drop(&rest);
  lisp_drop(&line);
  lisp_drop(&location);
  return result;
}

static bool c_declarator_contains_identifier(Buffer *buffer, TSNode node,
                                             const char *wanted) {
  if (strcmp(ts_node_type(node), "identifier") == 0) {
    size_t start = treesit_byte_to_char(buffer, ts_node_start_byte(node));
    size_t end = treesit_byte_to_char(buffer, ts_node_end_byte(node));
    char *text =
        end >= start ? buffer_substring_c(buffer, start, end - start) : NULL;
    bool match = text && strcmp(text, wanted) == 0;
    free(text);
    return match;
  }
  uint32_t count = ts_node_child_count(node);
  for (uint32_t i = 0; i < count; ++i)
    if (c_declarator_contains_identifier(buffer, ts_node_child(node, i),
                                         wanted))
      return true;
  return false;
}

static bool c_find_function_definition(Buffer *buffer, TSNode node,
                                       const char *wanted, size_t *position) {
  if (strcmp(ts_node_type(node), "function_definition") == 0) {
    TSNode declarator =
        ts_node_child_by_field_name(node, "declarator", strlen("declarator"));
    if (!ts_node_is_null(declarator) &&
        c_declarator_contains_identifier(buffer, declarator, wanted)) {
      *position = treesit_byte_to_char(buffer, ts_node_start_byte(node));
      return true;
    }
  }
  uint32_t count = ts_node_child_count(node);
  for (uint32_t i = 0; i < count; ++i)
    if (c_find_function_definition(buffer, ts_node_child(node, i), wanted,
                                   position))
      return true;
  return false;
}

/* Resolve registered C primitives to their actual function body when C
 * Tree-sitter is available.  Registration-site line metadata remains the
 * fallback, since not every primitive has an editable C source buffer. */
static Lisp lisp_native_function_source_buffer_position(Lisp name_lisp) {
  if (!lisp_is_symbol(name_lisp) && !lisp_is_string(name_lisp))
    lisp_wrong_type_arg("%native-function-source-buffer-position", 1,
                        name_lisp);
  char *name = lisp_is_symbol(name_lisp) ? strdup(lisp_symbol_name(name_lisp))
                                         : lisp_to_locale_string(name_lisp);
  if (!name)
    return LISP_NIL;

  Lisp symbol = lisp_from_locale_symbol(name);
  bool bound = false;
  Lisp procedure = lisp_symbol_value(symbol, &bound);
  lisp_drop(&symbol);
  free(name);
  if (!bound || !lisp_is_procedure(procedure)) {
    lisp_drop(&procedure);
    return LISP_NIL;
  }

  Lisp file_key = lisp_from_locale_symbol("find-function-source-file");
  Lisp function_key =
      lisp_from_locale_symbol("find-function-native-function-name");
  Lisp filename = lisp_object_property(procedure, file_key);
  Lisp function_name = lisp_object_property(procedure, function_key);
  lisp_drop(&file_key);
  lisp_drop(&function_key);
  lisp_drop(&procedure);
  if (!lisp_is_string(filename) || !lisp_is_string(function_name)) {
    lisp_drop(&filename);
    lisp_drop(&function_name);
    return LISP_NIL;
  }
  Lisp recorded = filename;
  filename = absolute_source_name(recorded);
  lisp_drop(&recorded);

  Lisp args[] = {filename};
  Lisp buffer_object = lisp_call_named("find-file-noselect", 1, args);
  Buffer *buffer = lisp_is_buffer_object(buffer_object)
                       ? lisp_to_buffer(buffer_object)
                       : NULL;
  Lisp result = LISP_NIL;
  if (buffer && buffer->ts_state) {
    treesit_reparse_if_needed(buffer);
    if (buffer->ts_state->tree) {
      char *wanted = lisp_to_locale_string(function_name);
      size_t position = 0;
      if (wanted && c_find_function_definition(
                        buffer, ts_tree_root_node(buffer->ts_state->tree),
                        wanted, &position)) {
        Lisp position_lisp = lisp_from_int((int64_t)position);
        result = lisp_cons(buffer_object, position_lisp);
        lisp_drop(&position_lisp);
      }
      free(wanted);
    }
  }
  lisp_drop(&buffer_object);
  lisp_drop(&filename);
  lisp_drop(&function_name);
  return result;
}

static Lisp lisp_backtrace_details(void) {
  if (!current_buffer)
    return LISP_NIL;
  Lisp key = lisp_from_utf8_symbol("backtrace-detail");
  Lisp value = get_text_property(current_buffer, current_buffer->pt, key);
  lisp_drop(&key);
  if (!lisp_is_string(value)) {
    message("No diagnostic details at point");
    return LISP_NIL;
  }
  char *text = lisp_to_locale_string(value);
  key = lisp_from_utf8_symbol("diagnostic-phase");
  bool compiler =
      !lisp_nil_p(get_text_property(current_buffer, current_buffer->pt, key));
  lisp_drop(&key);
  const char *name = compiler ? "*Compiler Output*" : "*Debugger Details*";
  Buffer *details = get_buffer(name);
  if (!details)
    details = buffer_create(name);
  if (details) {
    replace_help_buffer(details, text);
    set_backtrace_buffer_mode(details);
    if (!batch_mode)
      display_buffer(details);
  }
  free(text);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_backtrace_describe_frame(void) {
  if (!current_buffer)
    return LISP_NIL;
  Lisp key = lisp_from_utf8_symbol("backtrace-function");
  Lisp function = get_text_property(current_buffer, current_buffer->pt, key);
  lisp_drop(&key);
  if (!lisp_is_string(function)) {
    message("No captured frame at point");
    return LISP_NIL;
  }
  char *name = lisp_to_locale_string(function);
  Lisp procedure = lisp_lookup(name, NULL);
  if (lisp_is_true(lisp_procedure_p(procedure)))
    describe_function_report(name, procedure);
  else
    message("Captured function %s is no longer available", name);
  lisp_drop(&procedure);
  free(name);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_backtrace_visit_frame(void) {
  if (!current_buffer)
    return LISP_NIL;
  Lisp key = lisp_from_utf8_symbol("backtrace-source");
  Lisp source = get_text_property(current_buffer, current_buffer->pt, key);
  lisp_drop(&key);
  if (!lisp_is_string(source)) {
    message("No captured definition source for this boundary frame");
    return LISP_NIL;
  }
  Lisp path = lisp_own(source);
  key = lisp_from_utf8_symbol("backtrace-line");
  Lisp value = get_text_property(current_buffer, current_buffer->pt, key);
  size_t line = lisp_is_integer(value) ? lisp_to_size_t(value) : 1;
  lisp_drop(&key);
  key = lisp_from_utf8_symbol("backtrace-column");
  value = get_text_property(current_buffer, current_buffer->pt, key);
  size_t column = lisp_is_integer(value) ? lisp_to_size_t(value) : 1;
  lisp_drop(&key);
  Lisp find_file = lisp_lookup("find-file", NULL);
  if (lisp_is_true(lisp_procedure_p(find_file))) {
    Lisp result = lisp_call_1(find_file, path);
    lisp_drop(&result);
    if (current_buffer) {
      size_t start = line_start_for_line(current_buffer, line ? line - 1 : 0);
      size_t limit = rope_char_length(current_buffer->rope);
      size_t offset = column ? column - 1 : 0;
      size_t byte = rope_char_to_byte(current_buffer->rope, start);
      size_t end_byte = rope_char_to_byte(current_buffer->rope, limit);
      set_point(rope_byte_to_char(
          current_buffer->rope,
          byte + (offset < end_byte - byte ? offset : end_byte - byte)));
    }
  }
  lisp_drop(&find_file);
  lisp_drop(&path);
  return LISP_UNSPECIFIED;
}

static void lisp_help_find_source_native(void) {
  (void)lisp_help_find_source();
}

static void style_help_source_link(Buffer *buffer, const char *report,
                                   const char *token) {
  const char *match = strstr(report, token);
  if (!match)
    return;
  size_t start_byte = (size_t)(match - report);
  size_t end_byte = start_byte + strlen(token);
  size_t start = rope_byte_to_char(buffer->rope, start_byte);
  size_t end = rope_byte_to_char(buffer->rope, end_byte);
  put_text_property(buffer, start, end,
                    lisp_from_utf8_symbol("helpful-source-link"), LISP_T);
  put_text_property(buffer, start, end, lisp_from_utf8_symbol("face"),
                    lisp_from_int(face_id_from_name("help-key-binding")));
}

static const char *lisp_help_find_source_doc =
    "Visit the source location for the most recently described definition.";

static char *help_definition_documentation(const char *name, bool variable) {
  const char *image_doc =
      variable ? NULL
               : glemax_monad_image_documentation(lisp_monad_image(), name);
  if (image_doc && *image_doc)
    return strdup(image_doc);

  Lisp symbol = lisp_from_locale_symbol(name);
  Lisp documentation = lisp_own(LISP_NIL);
  if (variable) {
    documentation =
        lisp_object_property(symbol, lisp_from_locale_symbol("documentation"));
  } else {
    bool found = false;
    Lisp procedure = lisp_lookup_canonical_command(name, &found);
    if (found && lisp_is_true(lisp_procedure_p(procedure)))
      documentation = lisp_procedure_property(
          procedure, lisp_from_locale_symbol("documentation"));
    lisp_drop(&procedure);
  }
  char *result = lisp_is_string(documentation)
                     ? lisp_to_locale_string(documentation)
                     : NULL;
  lisp_drop(&documentation);
  lisp_drop(&symbol);
  if (result && *result)
    return result;
  free(result);
  return NULL;
}

static size_t help_apropos_scan_names(Lisp names, bool variable, regex_t *regex,
                                      char **report, size_t *length,
                                      size_t *capacity, Lisp *rows) {
  size_t matches = 0;
  Lisp cursor = lisp_own(names);
  while (lisp_is_pair(cursor)) {
    Lisp symbol = lisp_car(cursor);
    const char *name = lisp_symbol_name(symbol);
    char *documentation =
        name ? help_definition_documentation(name, variable) : NULL;
    bool matched =
        name &&
        (regexec(regex, name, 0, NULL, 0) == 0 ||
         (documentation && regexec(regex, documentation, 0, NULL, 0) == 0));
    if (matched) {
      const char *text = documentation ? documentation : "Not documented.";
      size_t excerpt = strcspn(text, "\n");
      if (excerpt > 180)
        excerpt = 180;
      while (excerpt > 0 && (((unsigned char)text[excerpt] & 0xc0) == 0x80))
        excerpt--;
      report_append(report, length, capacity, "%s (%s)\n  %.*s\n\n", name,
                    variable ? "variable" : "function", (int)excerpt, text);
      char excerpt_text[181];
      memcpy(excerpt_text, text, excerpt);
      excerpt_text[excerpt] = '\0';
      Lisp row_name = lisp_from_locale_string(name);
      Lisp row_kind =
          lisp_from_locale_symbol(variable ? "variable" : "function");
      Lisp row_documentation = lisp_from_locale_string(excerpt_text);
      Lisp row = lisp_list_3(row_name, row_kind, row_documentation);
      Lisp next = lisp_cons(row, *rows);
      lisp_drop(&row_name);
      lisp_drop(&row_kind);
      lisp_drop(&row_documentation);
      lisp_drop(&row);
      lisp_drop(rows);
      *rows = next;
      matches++;
    }
    free(documentation);
    lisp_drop(&symbol);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  lisp_drop(&cursor);
  return matches;
}

static Lisp lisp_apropos_documentation(Lisp pattern_arg) {
  char *pattern = NULL;
  if (LISP_UNBOUND_P(pattern_arg) || lisp_is_false(pattern_arg))
    pattern = read_from_minibuffer(
        "Apropos documentation (regexp): ", NULL,
        lisp_from_locale_symbol("apropos-documentation-history"));
  else if (lisp_is_string(pattern_arg))
    pattern = lisp_to_locale_string(pattern_arg);
  else
    lisp_wrong_type_arg("apropos-documentation", 1, pattern_arg);
  if (!pattern || !*pattern) {
    free(pattern);
    return LISP_UNSPECIFIED;
  }
  regex_t regex;
  int status = regcomp(&regex, pattern, REG_EXTENDED | REG_ICASE);
  if (status != 0) {
    char error[256];
    regerror(status, &regex, error, sizeof(error));
    message("Invalid regular expression: %s", error);
    free(pattern);
    return LISP_UNSPECIFIED;
  }

  char *report = NULL;
  size_t length = 0, capacity = 0;
  Lisp reversed_rows = lisp_own(LISP_NIL);
  Lisp functions = function_completion_names();
  Lisp variables = variable_completion_names();
  size_t matches = help_apropos_scan_names(functions, false, &regex, &report,
                                           &length, &capacity, &reversed_rows);
  matches += help_apropos_scan_names(variables, true, &regex, &report, &length,
                                     &capacity, &reversed_rows);
  lisp_drop(&functions);
  lisp_drop(&variables);
  regfree(&regex);
  Lisp rows = lisp_reverse(reversed_rows);
  lisp_drop(&reversed_rows);

  char *header = NULL;
  if (asprintf(&header, "Apropos: %s\n\n", pattern) < 0)
    header = NULL;
  if (!report)
    report = strdup("");
  if (header && report) {
    const char *body = matches ? report : "No matching documentation.\n";
    size_t total = strlen(header) + strlen(body) + 1;
    char *complete = malloc(total);
    if (complete) {
      snprintf(complete, total, "%s%s", header, body);
      bool renderer_bound = false;
      Lisp renderer =
          lisp_lookup("apropos--insert-documentation-results", &renderer_bound);
      if (renderer_bound && lisp_is_true(lisp_procedure_p(renderer))) {
        Lisp query = lisp_from_locale_string(pattern);
        Lisp args[] = {query, rows};
        Lisp rendered = lisp_call(renderer, 2, args);
        lisp_drop(&rendered);
        lisp_drop(&query);
      } else {
        Lisp text = lisp_from_locale_string(complete);
        lisp_help_display_report(text);
        lisp_drop(&text);
      }
      lisp_drop(&renderer);
      free(complete);
    }
  }
  lisp_drop(&rows);
  free(header);
  free(report);
  free(pattern);
  return LISP_UNSPECIFIED;
}

static void lisp_apropos_documentation_native(void) {
  (void)lisp_apropos_documentation(LISP_NIL);
}

static const char *lisp_apropos_documentation_doc =
    "Search function and variable names and documentation with REGEXP. "
    "Interactively, read REGEXP with the minibuffer.";

static void describe_variable_named(char *name) {
  if (!name || !*name) {
    free(name);
    return;
  }

  Lisp symbol = lisp_from_locale_symbol(name);
  bool bound = false;
  Lisp value = described_variable_value(symbol, &bound);
  if (!bound) {
    message("%s is void as a variable", name);
    free(name);
    return;
  }

  help_remember_described_symbol(name);

  char *value_text = describe_scheme_value(value);
  if (!value_text)
    value_text = strdup("nil");
  Lisp documentation =
      lisp_object_property(symbol, lisp_from_locale_symbol("documentation"));
  char *doc = lisp_is_string(documentation)
                  ? lisp_to_locale_string(documentation)
                  : strdup("Not documented as a variable.");
  if (!doc)
    doc = strdup("Not documented as a variable.");

  Lisp custom_type =
      lisp_object_property(symbol, lisp_from_locale_symbol("custom-type"));
  Lisp custom_version =
      lisp_object_property(symbol, lisp_from_locale_symbol("custom-version"));
  Lisp standard_value =
      lisp_object_property(symbol, lisp_from_locale_symbol("standard-value"));
  bool customizable = !lisp_is_false(custom_type);

  char *custom_type_text =
      customizable ? describe_scheme_value(custom_type) : strdup("");
  char *custom_version_text = lisp_is_string(custom_version)
                                  ? lisp_to_locale_string(custom_version)
                                  : strdup("");
  char *custom_version_property_text =
      lisp_is_string(custom_version) ? describe_scheme_value(custom_version)
                                     : strdup("");
  char *standard_value_text =
      customizable ? describe_scheme_value(standard_value) : strdup("");
  if (!custom_type_text)
    custom_type_text = strdup("");
  if (!custom_version_text)
    custom_version_text = strdup("");
  if (!custom_version_property_text)
    custom_version_property_text = strdup("");
  if (!standard_value_text)
    standard_value_text = strdup("");

  GlemaxMonadDefinitionInfo definition_info = {0};
  (void)glemax_monad_image_definition_info(lisp_monad_image(), name,
                                           &definition_info);
  char type_line[600] = "";
  if (definition_info.type_signature[0])
    snprintf(type_line, sizeof(type_line), "Inferred Type\n%s\n\n",
             definition_info.type_signature);
  char source_location[1200];
  if (definition_info.has_source)
    snprintf(source_location, sizeof(source_location), "%s:%u:%u",
             definition_info.source_name, definition_info.line,
             definition_info.column);
  else
    snprintf(source_location, sizeof(source_location),
             "Source location unavailable for the current definition.");

  // Keep the report scannable while avoiding invented source locations or
  // source forms: live definitions can come from init files or any module.
  const char *kind = customizable ? "customizable variable" : "variable";
  size_t version_line_size = strlen(custom_version_text) + 96;
  char *version_line = malloc(version_line_size);
  if (!version_line)
    version_line = strdup("");
  else if (*custom_version_text)
    snprintf(version_line, version_line_size,
             "Customization metadata version: %s.\n\n", custom_version_text);
  else
    version_line[0] = '\0';
  size_t size = 2 * strlen(name) + strlen(kind) + 2 * strlen(value_text) +
                2 * strlen(doc) + strlen(custom_type_text) +
                2 * strlen(custom_version_text) +
                strlen(custom_version_property_text) +
                strlen(standard_value_text) + strlen(source_location) +
                strlen(version_line) + 1024;
  char *report = malloc(size);
  if (report) {
    snprintf(report, size,
             "%s is a %s.\n\n"
             "Value\n\n%s\n\n"
             "%s"
             "%s"
             "Documentation\n%s\n\n"
             "%s"
             "Source Code\n"
             "%s\n"
             "%s"
             "\n"
             "Symbol Properties\n"
             "%s%s%s%s%s%s%s%s"
             "variable-documentation\n  \"%s\"\n",
             name, kind, value_text, type_line,
             customizable ? "Set Customize\n\n" : "", doc, version_line,
             source_location,
             definition_info.has_source
                 ? "Use `help-find-source' to visit this definition.\n\n"
                 : "\n",
             customizable ? "custom-type\n  " : "",
             customizable ? custom_type_text : "", customizable ? "\n" : "",
             customizable ? "custom-version\n  " : "",
             customizable ? custom_version_property_text : "",
             customizable ? "\nstandard-value\n  " : "",
             customizable ? standard_value_text : "", customizable ? "\n" : "",
             doc);
    Buffer *help = get_buffer("*Help*");
    if (!help)
      help = buffer_create("*Help*");
    if (help) {
      replace_help_buffer(help, report);
      int heading_face = face_id_from_name("helpful-heading");
      style_help_token(help, report, "Value\n", heading_face);
      style_help_token(help, report, "Inferred Type\n", heading_face);
      style_help_token(help, report, "Documentation\n", heading_face);
      style_help_token(help, report, "Source Code\n", heading_face);
      style_help_token(help, report, "Symbol Properties\n", heading_face);
      if (customizable)
        style_help_token(help, report, "Set Customize\n", heading_face);
      if (!batch_mode)
        display_buffer(help);
    }
    free(report);
  }
  free(version_line);
  free(custom_type_text);
  free(custom_version_text);
  free(custom_version_property_text);
  free(standard_value_text);
  free(value_text);
  free(doc);
  free(name);
}

void describe_variable(void) {
  Lisp candidates = variable_completion_names();
  char *name = read_from_minibuffer_with_completion_display(
      "Describe variable: ", NULL, candidates, LISP_NIL,
      lisp_from_utf8_symbol("variable-name-history"),
      MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA);
  lisp_drop(&candidates);
  describe_variable_named(name);
}

static Lisp lisp_describe_variable_by_name(Lisp name_arg) {
  char *name = NULL;
  if (lisp_is_string(name_arg)) {
    name = lisp_to_locale_string(name_arg);
  } else if (lisp_is_symbol(name_arg)) {
    Lisp string = lisp_symbol_to_string(name_arg);
    name = lisp_to_locale_string(string);
    lisp_drop(&string);
  } else {
    lisp_wrong_type_arg("%describe-variable-by-name", 1, name_arg);
  }
  if (!name)
    lisp_errorf("%describe-variable-by-name", "out of memory");
  describe_variable_named(name);
  return LISP_UNSPECIFIED;
}

// NOTE This is our way to do (interactive) for C functions
// passed to scheme, so later M-x will have access
// to all commands registered trough this macro
#define DEFINE_MONAD_COMMAND(lisp_name, c_func, doc_string)                    \
  static Lisp lisp_name(Lisp arg) {                                            \
    PrefixArg _prefix;                                                    \
    prefix_arg_scope_begin(&_prefix, arg, #lisp_name);                         \
    c_func();                                                                  \
    prefix_arg_scope_end(&_prefix);                                            \
    return LISP_UNSPECIFIED;                                                   \
  }                                                                            \
  static void lisp_name##_native(void) { c_func(); }                           \
  static const char *lisp_name##_doc __attribute__((unused)) = doc_string;

#include "theme.h"

DEFINE_MONAD_COMMAND(
    lisp_self_insert_command, self_insert_command,
    "Insert the character you type."
    "Whichever character C you type to run this command is inserted."
    "The numeric prefix argument N says how many times to repeat the insertion."
    "Before insertion, `expand-abbrev' is executed if the inserted character "
    "does"
    "not have word syntax and the previous character in the buffer does."
    "After insertion, `internal-auto-fill' is called if"
    "`auto-fill-function' is non-nil and if the `auto-fill-chars' table has"
    "a non-nil value for the inserted character.  At the end, it runs"
    "`post-self-insert-hook'.");

/* While output goes to a file or a string, `newline' ends a line of that output:
 * Emacs makes the output buffer current there. */
static void newline_command(void) {
  if (!lisp_output_redirected()) {
    newline();
    return;
  }
  Lisp port = lisp_wrap_port(lisp_current_output_port());
  Lisp line_end = lisp_string("\n");
  for (int count = get_prefix_arg(); count > 0; count--)
    lisp_display(line_end, port);
  lisp_drop(&line_end);
  lisp_drop(&port);
}

DEFINE_MONAD_COMMAND(
    my_lisp_newline, newline_command,
    "Insert a newline, and move to left margin of the new line.\n"
    "With prefix argument ARG, insert that many newlines.\n"
    "\n"
    "TODO If `electric-indent-mode' is enabled, this indents the final new "
    "line\n"
    "that it adds, and reindents the preceding line.  To just insert\n"
    "a newline, use \\[electric-indent-just-newline].");

DEFINE_MONAD_COMMAND(
    lisp_open_line, open_line,
    "Insert a newline and leave point before it.\n"
    "TODO If there is a fill prefix and/or a `left-margin', insert them on\n"
    "the new line if the line would have been blank.\n"
    "With arg N, insert N newlines.");

DEFINE_MONAD_COMMAND(
    lisp_split_line, split_line,
    "Split current line, moving portion beyond point vertically down.\n"
    "TODO If the current line starts with `fill-prefix', insert it on the new\n"
    "line as well.  With prefix ARG, don't insert `fill-prefix' on new line.\n"
    "\n"
    "TODO When called from Lisp code, ARG may be a prefix string to copy.");

DEFINE_MONAD_COMMAND(
    lisp_kill_line, kill_line,
    "Kill the rest of the current line; if no nonblanks there, kill thru "
    "newline.\n"
    "With prefix argument ARG, kill that many lines from point.\n"
    "Negative arguments kill lines backward.\n"
    "With zero argument, kills the text before point on the current line.\n"
    "\n"
    "When calling from a program, a number counts as a prefix arg.\n"
    "\n"
    "To kill a whole line, when point is not at the beginning, type \\\n"
    "\\[move-beginning-of-line] \\[kill-line] \\[kill-line].\n"
    "\n"
    "If option `kill-whole-line' is #t, then this command kills the whole "
    "line\n"
    "including its terminating newline, when used at the beginning of a line\n"
    "with no argument.  As a consequence, you can always kill a whole line\n"
    "by typing \\[move-beginning-of-line] \\[kill-line].\n"
    "\n"
    "If you want to append the killed line to the last killed text,\n"
    "use \\[append-next-kill] before \\[kill-line].\n"
    "\n"
    "TODO If the buffer is read-only, Glemax will beep and refrain from "
    "deleting\n"
    "the line, but put the line in the kill ring anyway.  This means that\n"
    "you can use this command to copy text from a read-only buffer.\n"
    "\(If the variable `kill-read-only-ok' is #t, then this won't\n"
    "even beep.\n");

DEFINE_MONAD_COMMAND(
    lisp_kill_word, kill_word,
    "Kill characters forward until encountering the end of a word.\n"
    "With argument ARG, do this that many times.");

DEFINE_MONAD_COMMAND(
    lisp_backward_kill_word, backward_kill_word,
    "Kill characters backward until encountering the beginning of a word."
    "With argument ARG, do this that many times.");

static const char *lisp_kill_region_doc =
    "Kill (\"cut\") text between point and mark.\n"
    "This deletes the text from the buffer and saves it in the kill ring.\n"
    "The command \\[yank] can retrieve it from there.\n"
    "\(If you want to save the region without killing it, use "
    "\\[kill-ring-save].)\n"
    "\n"
    "TODO If you want to append the killed region to the last killed text,\n"
    "use \\[append-next-kill] before \\[kill-region].\n"
    "\n"
    "TODO Any command that calls this function is a \"kill command\".\n"
    "If the previous command was also a kill command,\n"
    "the text killed this time appends to the text killed last time\n"
    "to make one entry in the kill ring.\n"
    "\n"
    "TODO If the buffer is read-only, Glemax will beep and refrain from "
    "deleting\n"
    "the text, but put the text in the kill ring anyway.  This means that\n"
    "you can use the killing commands to copy text from a read-only buffer.";

DEFINE_MONAD_COMMAND(lisp_copy_region_as_kill, copy_region_as_kill,
                     "Save the region as if killed, but don't kill it."
                     "\n"
                     "In Transient Mark mode, deactivate the mark.");

DEFINE_MONAD_COMMAND(
    lisp_yank, yank,
    "Reinsert (\"paste\") the last stretch of killed text.\n"
    "More precisely, reinsert the most recent kill, which is the stretch of\n"
    "text most recently killed OR yanked, as returned by `current-kill' "
    "(which\n"
    "see).  Put point at the end, and set mark at the beginning without\n"
    "activating it. With just \\[universal-argument] as argument, put point\n"
    "at beginning, and mark at end.\n"
    "TODO With argument N, reinsert the Nth most recent kill.\n"
    "\n"
    "TODO This command honors the `yank-handled-properties' and\n"
    "`yank-excluded-properties' variables, and the `yank-handler' text\n"
    "property, as described below.\n"
    "\n"
    "Properties listed in `yank-handled-properties' are processed,\n"
    "then those listed in `yank-excluded-properties' are discarded.");

DEFINE_MONAD_COMMAND(
    lisp_duplicate_line, duplicate_line,
    "Duplicate the current line N times."
    "Interactively, N is the prefix numeric argument, and defaults to 1."
    "The user option `duplicate-line-final-position' specifies where to"
    "move point after duplicating the line."
    "Also see the `copy-from-above-command' command.");

DEFINE_MONAD_COMMAND(lisp_duplicate_region, duplicate_region, NULL);

DEFINE_MONAD_COMMAND(
    lisp_duplicate_dwim, duplicate_dwim,
    "Duplicate the current line or region N times."
    "If the region is inactive, duplicate the current line (like "
    "`duplicate-line')."
    "Otherwise, duplicate the region, which remains active afterwards."
    "If the region is rectangular, duplicate on its right-hand side."
    "Interactively, N is the prefix numeric argument, and defaults to 1."
    "The variables `duplicate-line-final-position' and"
    "`duplicate-region-final-position' control the position of point"
    "and the region after the duplication.");

DEFINE_MONAD_COMMAND(
    lisp_set_goal_column, set_goal_column,
    "Freeze the current column in `goal-column', so vertical motion keeps that"
    "column.  With prefix argument N, freeze column N instead.");
DEFINE_MONAD_COMMAND(lisp_read_only_mode, read_only_mode,
                     "Change whether the current buffer is read-only.");

// TODO Add Docstring for all those commands...

DEFINE_MONAD_COMMAND(lisp_save_buffer, save_buffer, NULL);

static Lisp lisp_set_mark_command(Lisp arg) {
  bool explicit_prefix = !LISP_UNBOUND_P(arg) && lisp_is_true(arg);
  PrefixArg prefix;
  if (explicit_prefix) {
    prefix_arg_scope_begin(&prefix, arg, "set-mark-command");
    set_mark_command(true);
    prefix_arg_scope_end(&prefix);
  } else {
    set_mark_command(false);
  }
  return LISP_UNSPECIFIED;
}
static const char *lisp_set_mark_command_doc =
    "Set the mark where point is, and activate it; or jump to the mark."
    "Setting the mark also alters the region, which is the text"
    "between point and mark; this is the closest equivalent in"
    "Emacs to what some editors call the \"selection\"."
    "\n"
    "With no prefix argument, set the mark at point, and push the"
    "old mark position on local mark ring.  Also push the new mark on"
    "global mark ring, if the previous mark was set in another buffer."
    "\n"
    "When Transient Mark Mode is off, immediately repeating this"
    "command activates `transient-mark-mode' temporarily."
    "\n"
    "With prefix argument (e.g., \\[universal-argument] \\[set-mark-command]),"
    "jump to the mark, and set the mark from"
    "position popped off the local mark ring (this does not affect the global"
    "mark ring).  Use \\[pop-global-mark] to jump to a mark popped off the "
    "global"
    "mark ring (see `pop-global-mark')."
    "\n"
    "If `set-mark-command-repeat-pop' is non-nil, repeating"
    "the \\[set-mark-command] command with no prefix argument pops the next "
    "position"
    "off the local (or global) mark ring and jumps there."
    "\n"
    "With \\[universal-argument] \\[universal-argument] as prefix"
    "argument, unconditionally set mark where point is, even if"
    "`set-mark-command-repeat-pop' is non-nil."
    "\n"
    "Novice Emacs Lisp programmers often try to use the mark for the wrong"
    "purposes.  See the documentation of `set-mark' for more information.";

DEFINE_MONAD_COMMAND(lisp_delete_char, delete_char, NULL);
DEFINE_MONAD_COMMAND(lisp_delete_backward_char, delete_backward_char, NULL);

DEFINE_MONAD_COMMAND(
    lisp_capitalize_word, capitalize_word,
    "Capitalize from point to the end of word, moving over."
    "With numerical argument ARG, capitalize the next ARG-1 words as well."
    "This gives the word(s) a first character in upper case"
    "and the rest lower case."
    "\n"
    "If point is in the middle of a word, the part of that word before point"
    "is ignored when moving forward."
    "\n"
    "With negative argument, capitalize previous words but do not move.");

DEFINE_MONAD_COMMAND(
    lisp_downcase_word, downcase_word,
    "Convert to lower case from point to end of word, moving over."
    "\n"
    "If point is in the middle of a word, the part of that word before point"
    "is ignored when moving forward."
    "\n"
    "With negative argument, convert previous words but do not move.");

DEFINE_MONAD_COMMAND(
    lisp_upcase_word, upcase_word,
    "Convert to upper case from point to end of word, moving over."
    "\n"
    "If point is in the middle of a word, the part of that word before point"
    "is ignored when moving forward."
    "\n"
    "With negative argument, convert previous words but do not move."
    "See also `capitalize-word'.");

DEFINE_MONAD_COMMAND(
    lisp_transpose_chars, transpose_chars,
    "Interchange characters around point, moving forward one character."
    "With prefix arg ARG, effect is to take character before point"
    "and drag it forward past ARG other characters (backward if ARG negative)."
    "If at end of line, the previous two chars are exchanged.");

DEFINE_MONAD_COMMAND(
    lisp_transpose_words, transpose_words,
    "Interchange words around point, leaving point at end of them."
    "With prefix arg ARG, effect is to take word before or around point"
    "and drag it forward past ARG other words (backward if ARG negative)."
    "If ARG is zero, the words around or after point and around or after mark"
    "are interchanged.");

DEFINE_MONAD_COMMAND(
    lisp_transpose_lines, transpose_lines,
    "Transpose the current line with the adjacent line."
    "With a positive argument, move the current line forward; with a negative"
    " argument, move it backward.");

DEFINE_MONAD_COMMAND(
    lisp_forward_list, forward_list,
    "Move forward across one balanced group of parentheses."
    "This command will also work on other parentheses-like expressions"
    "defined by the current language mode."
    "With ARG, do it that many times."
    "Negative arg -N means move backward across N groups of parentheses."
    "This command assumes point is not in a string or comment."
    "Calls `forward-list-function' to do the work, if that is non-nil."
    "If INTERACTIVE is non-nil, as it is interactively,"
    "report errors as appropriate for this kind of usage.");

DEFINE_MONAD_COMMAND(
    lisp_backward_list, backward_list,
    "Move backward across one balanced group of parentheses."
    "This command will also work on other parentheses-like expressions"
    "defined by the current language mode."
    "With ARG, do it that many times."
    "Negative arg -N means move forward across N groups of parentheses."
    "This command assumes point is not in a string or comment."
    "Uses `forward-list' to do the work."
    "If INTERACTIVE is non-nil, as it is interactively,"
    "report errors as appropriate for this kind of usage.");

DEFINE_MONAD_COMMAND(
    lisp_down_list, down_list,
    "Move forward down one level of parentheses."
    "This command also works on other parentheses-like expressions"
    "understood by the current language mode."
    "With ARG, do this that many times."
    "A negative argument moves backward but still goes down a level."
    "This command assumes point is not in a string or comment.");

DEFINE_MONAD_COMMAND(
    lisp_forward_sexp, forward_sexp,
    "Move forward across one balanced expression (sexp)."
    "With ARG, do it that many times.  Negative arg -N means move"
    "backward across N balanced expressions.  This command assumes"
    "point is not in a string or comment.  Calls"
    "`forward-sexp-function' to do the work, if that is non-nil."
    "If unable to move over a sexp, signal `scan-error' with three"
    "arguments: a message, the start of the obstacle (usually a"
    "parenthesis or list marker of some kind), and end of the"
    "obstacle.  If INTERACTIVE is non-nil, as it is interactively,"
    "report errors as appropriate for this kind of usage.");

DEFINE_MONAD_COMMAND(lisp_backward_sexp, backward_sexp,
                     "Move backward across one balanced expression (sexp)."
                     "With ARG, do it that many times.  Negative arg -N means"
                     "move forward across N balanced expressions."
                     "This command assumes point is not in a string or comment."
                     "Uses `forward-sexp' to do the work."
                     "If INTERACTIVE is non-nil, as it is interactively,"
                     "report errors as appropriate for this kind of usage.");

DEFINE_MONAD_COMMAND(lisp_kill_sexp, kill_sexp,
                     "Kill the sexp (balanced expression) following point."
                     "With ARG, kill that many sexps after point."
                     "Negative arg -N means kill N sexps before point."
                     "This command assumes point is not in a string or comment."
                     "If INTERACTIVE is non-nil, as it is interactively,"
                     "report errors as appropriate for this kind of usage.");

DEFINE_MONAD_COMMAND(
    lisp_mark_sexp, mark_sexp,
    "Set mark ARG sexps from point or move mark one sexp."
    "When called from Lisp with ALLOW-EXTEND omitted or nil, mark is"
    "set ARG sexps from point."
    "With ARG and ALLOW-EXTEND both non-nil (interactively, with prefix"
    "argument), the place to which mark goes is the same place \\[forward-sexp]"
    "would move to with the same argument; if the mark is active, it moves"
    "ARG sexps from its current position, otherwise it is set ARG sexps"
    "from point."
    "When invoked interactively without a prefix argument and no active"
    "region, mark moves one sexp forward."
    "When invoked interactively without a prefix argument, and region"
    "is active, mark moves one sexp away of point (i.e., forward"
    "if mark is at or after point, back if mark is before point), thus"
    "extending the region by one sexp.  Since the direction of region"
    "extension depends on the relative position of mark and point, you"
    "can change the direction by \\[exchange-point-and-mark]."
    "This command assumes point is not in a string or comment.");

static Lisp lisp_forward_char(Lisp arg) {
  PrefixArg prefix;
  prefix_arg_scope_begin(&prefix, arg, "forward-char");

  int n = get_prefix_arg();
  size_t before = current_buffer->pt;
  size_t limit = rope_char_length(current_buffer->rope);
  int64_t delta = (int64_t)n * 1;
  bool out_of_range =
      delta<0 ? (uint64_t)(-delta) > (uint64_t)before : (uint64_t)delta>(
          uint64_t)(limit - before);

  forward_char();
  prefix_arg_scope_end(&prefix);

  if (out_of_range) {
    lisp_throw("args-out-of-range",
               lisp_list_2(lisp_from_size_t(before), lisp_from_int(n)));
  }
  return LISP_UNSPECIFIED;
}
static const char *lisp_forward_char_doc =
    "Move point N characters forward (backward if N is negative)."
    "\n"
    "On reaching end or beginning of buffer, stop and signal error."
    "Interactively, N is the numeric prefix argument."
    "If N is omitted, move point 1 character forward."
    "\n"
    "Depending on the bidirectional context, the movement may be to the"
    "right or to the left on the screen.  This is in contrast with"
    "`right-char', which see.";

/* Physical cursor keys use the editor operation directly.  The full Lisp
 * wrapper above retains its interactive out-of-range error for M-x and Lisp
 * callers; the command loop's keypress behavior is to stop at the edge. */
static void lisp_forward_char_native(void) { forward_char(); }

static Lisp lisp_backward_char(Lisp arg) {
  PrefixArg prefix;
  prefix_arg_scope_begin(&prefix, arg, "backward-char");

  int n = get_prefix_arg();
  size_t before = current_buffer->pt;
  size_t limit = rope_char_length(current_buffer->rope);
  int64_t delta = (int64_t)n * -1;
  bool out_of_range =
      delta<0 ? (uint64_t)(-delta) > (uint64_t)before : (uint64_t)delta>(
          uint64_t)(limit - before);

  backward_char();
  prefix_arg_scope_end(&prefix);

  if (out_of_range) {
    lisp_throw("args-out-of-range",
               lisp_list_2(lisp_from_size_t(before), lisp_from_int(n)));
  }
  return LISP_UNSPECIFIED;
}
static const char *lisp_backward_char_doc =
    "Move point N characters backward (forward if N is negative)."
    "\n"
    "On attempt to pass beginning or end of buffer, stop and signal error."
    "Interactively, N is the numeric prefix argument."
    "If N is omitted, move point 1 character backward."
    "\n"
    "Depending on the bidirectional context, the movement may be to the"
    "right or to the left on the screen.  This is in contrast with"
    "left-char, which see.";

static void lisp_backward_char_native(void) { backward_char(); }

DEFINE_MONAD_COMMAND(
    lisp_next_line, next_line,
    "Move cursor vertically down ARG lines."
    "ARG defaults to 1."
    "\n"
    "If there is no character in the target line exactly under the current "
    "column,"
    "the cursor is positioned after the character in that line that spans this"
    "column, or at the end of the line if it is not long enough."
    "If there is no line in the buffer after this one, behavior depends on the"
    "value of `next-line-add-newlines'.  If #t, it inserts a newline character"
    "to create a line, and moves the cursor to that line.  Otherwise it moves "
    "the"
    "cursor to the end of the buffer."
    "\n"
    "If the variable `line-move-visual' is #t, this command moves"
    "by display lines.  Otherwise, it moves by buffer lines, without"
    "taking (TODO variable-width characters) or continued lines into account."
    "See \\[next-logical-line] for a command that always moves by buffer lines."
    "\n"
    "The command \\[set-goal-column] can be used to create"
    "a semipermanent goal column for this command."
    "Then instead of trying to move exactly vertically (or as close as "
    "possible),"
    "this command moves to the specified goal column (or as close as possible)."
    "The goal column is stored in the variable `goal-column', which is #f"
    "when there is no goal column.  TODO Note that setting `goal-column'"
    "overrides `line-move-visual' and causes this command to move by buffer"
    "lines rather than by display lines.");

DEFINE_MONAD_COMMAND(
    lisp_previous_line, previous_line,
    "Move cursor vertically up ARG lines."
    "ARG defaults to 1."
    "\n"
    "If there is no character in the target line exactly over the current "
    "column,"
    "the cursor is positioned after the character in that line that spans this"
    "column, or at the end of the line if it is not long enough."
    ""
    "If the variable `line-move-visual' is #t, this command moves"
    "by display lines.  Otherwise, it moves by buffer lines, without"
    "taking (TODO variable-width characters) or continued lines into account."
    "See \\[previous-logical-line] for a command that always moves by buffer "
    "lines."
    "\n"
    "The command \\[set-goal-column] can be used to create"
    "a semipermanent goal column for this command."
    "Then instead of trying to move exactly vertically (or as close as "
    "possible),"
    "this command moves to the specified goal column (or as close as possible)."
    "The goal column is stored in the variable `goal-column', which is #f"
    "when there is no goal column.  TODO Note that setting `goal-column'"
    "overrides `line-move-visual' and causes this command to move by buffer"
    "lines rather than by display lines.");

DEFINE_MONAD_COMMAND(lisp_line_move, line_move, "Move forward ARG lines.");

DEFINE_MONAD_COMMAND(lisp_line_move_logical, line_move_logical,
                     "Move forward ARG lines logically.");

DEFINE_MONAD_COMMAND(lisp_line_move_visual, line_move_visual,
                     "Move ARG lines forward visually.");

DEFINE_MONAD_COMMAND(
    lisp_next_logical_line, next_logical_line,
    "Move cursor vertically down ARG lines."
    "This is identical to `next-line', except that it always moves"
    "by logical lines instead of visual lines, ignoring the value of"
    "the variable `line-move-visual'.");

DEFINE_MONAD_COMMAND(
    lisp_previous_logical_line, previous_logical_line,
    "Move cursor vertically up ARG lines."
    "This is identical to `previous-line', except that it always moves"
    "by logical lines instead of visual lines, ignoring the value of"
    "the variable `line-move-visual'.");

DEFINE_MONAD_COMMAND(lisp_forward_word, forward_word, NULL);
DEFINE_MONAD_COMMAND(lisp_backward_word, backward_word, NULL);
DEFINE_MONAD_COMMAND(lisp_forward_paragraph, forward_paragraph, NULL);
DEFINE_MONAD_COMMAND(lisp_backward_paragraph, backward_paragraph, NULL);

DEFINE_MONAD_COMMAND(
    lisp_forward_page, forward_page,
    "Move forward to page boundary.  With arg, repeat, or go back if negative."
    "A page boundary is any line whose beginning matches the regexp"
    "`page-delimiter'.");

DEFINE_MONAD_COMMAND(
    lisp_backward_page, backward_page,
    "Move backward to page boundary.  With arg, repeat, or go fwd if negative."
    "A page boundary is any line whose beginning matches the regexp"
    "`page-delimiter'.");

DEFINE_MONAD_COMMAND(
    lisp_mark_page, mark_page,
    "Put mark at end of page, point at beginning."
    "A numeric arg specifies to move forward or backward by that many pages,"
    "thus marking a page other than the one point was originally in.");

DEFINE_MONAD_COMMAND(lisp_count_lines_page, count_lines_page,
                     "Report number of lines on current page, and how many are "
                     "before or after point.");

DEFINE_MONAD_COMMAND(
    lisp_beginning_of_line, beginning_of_line,
    "Move point to beginning of current line (in the logical order)."
    "With argument N not nil or 1, move forward N - 1 lines first."
    "If point reaches the beginning or end of buffer, it stops there."
    "\n"
    "This function constrains point to the current field unless this moves"
    "point to a different line from the original, unconstrained result."
    "If N is nil or 1, and a front-sticky field starts at point, the point"
    "does not move.  To ignore field boundaries bind"
    "`inhibit-field-text-motion' to t, or use the `forward-line' function"
    "instead.  For instance, `(forward-line 0)' does the same thing as"
    "`(beginning-of-line)', except that it ignores field boundaries.");

DEFINE_MONAD_COMMAND(
    lisp_end_of_line, end_of_line,
    "Move point to end of current line (in the logical order)."
    "With argument N not nil or 1, move forward N - 1 lines first."
    "If point reaches the beginning or end of buffer, it stops there."
    "To ignore intangibility, bind `inhibit-point-motion-hooks' to t."
    "\n"
    "This function constrains point to the current field unless this moves"
    "point to a different line from the original, unconstrained result.  If"
    "N is nil or 1, and a rear-sticky field ends at point, the point does"
    "not move.  To ignore field boundaries bind `inhibit-field-text-motion'"
    "to t.");

DEFINE_MONAD_COMMAND(lisp_beginning_of_visual_line, beginning_of_visual_line,
                     NULL);
DEFINE_MONAD_COMMAND(lisp_end_of_visual_line, end_of_visual_line, NULL);

DEFINE_MONAD_COMMAND(lisp_beginning_of_buffer, beginning_of_buffer, NULL);
DEFINE_MONAD_COMMAND(lisp_end_of_buffer, end_of_buffer, NULL);
DEFINE_MONAD_COMMAND(lisp_split_window_below, split_window_below, NULL);
DEFINE_MONAD_COMMAND(lisp_split_window_right, split_window_right, NULL);
DEFINE_MONAD_COMMAND(lisp_delete_window, delete_window, NULL);
DEFINE_MONAD_COMMAND(lisp_delete_other_windows, delete_other_windows, NULL);
DEFINE_MONAD_COMMAND(lisp_other_window, other_window, NULL);
DEFINE_MONAD_COMMAND(lisp_balance_windows, balance_windows, NULL);
DEFINE_MONAD_COMMAND(lisp_enlarge_window, enlarge_window, NULL);
DEFINE_MONAD_COMMAND(lisp_recenter, recenter, NULL);
DEFINE_MONAD_COMMAND(lisp_recenter_top_bottom, recenter_top_bottom, NULL);
DEFINE_MONAD_COMMAND(lisp_scroll_down_command, scroll_down_command, NULL);
DEFINE_MONAD_COMMAND(lisp_scroll_up_command, scroll_up_command, NULL);
DEFINE_MONAD_COMMAND(lisp_scroll_other_window, scroll_other_window, NULL);
DEFINE_MONAD_COMMAND(lisp_scroll_other_window_down, scroll_other_window_down,
                     NULL);
DEFINE_MONAD_COMMAND(lisp_move_to_window_line, move_to_window_line, NULL);
DEFINE_MONAD_COMMAND(lisp_move_to_window_line_top_bottom,
                     move_to_window_line_top_bottom, NULL);
DEFINE_MONAD_COMMAND(lisp_next_buffer, next_buffer, NULL);
DEFINE_MONAD_COMMAND(lisp_previous_buffer, previous_buffer, NULL);

DEFINE_MONAD_COMMAND(lisp_beginning_of_defun, beginning_of_defun, NULL);
DEFINE_MONAD_COMMAND(lisp_end_of_defun, end_of_defun, NULL);

static Buffer *buffer_arg(const char *subr, int argno, Lisp obj);

static char *describe_binding_command_name(KeyChordBinding *binding) {
  if (!binding)
    return strdup("undefined");
  monad_value_t *command_value = keychord_binding_command(binding);
  if (command_value) {
    Lisp proc = scheme_proc_for_monad_value(command_value);
    Lisp name = lisp_procedure_name(proc);
    if (lisp_is_true(name) && lisp_is_symbol(name))
      return lisp_to_locale_string(lisp_symbol_to_string(name));

    Lisp prop = lisp_procedure_property(proc, lisp_from_utf8_symbol("name"));
    if (lisp_is_true(prop) && lisp_is_symbol(prop))
      return lisp_to_locale_string(lisp_symbol_to_string(prop));

    prop = lisp_procedure_property(proc, lisp_from_utf8_symbol("glemax-name"));
    if (lisp_is_true(prop) && lisp_is_string(prop))
      return lisp_to_locale_string(prop);
  }
  if (binding->description && *binding->description)
    return strdup(binding->description);
  return strdup("undefined");
}

static Lisp lisp_describe_key_briefly(Lisp key_list, Lisp insert_flag,
                                      Lisp buffer_obj) {
  // No explicit KEY-LIST means interactive capture.  The raw interceptor
  // is the state machine: it keeps collecting prefix chords until a
  // complete binding is reached, exactly as the interactive command does.
  if (LISP_UNBOUND_P(key_list)) {
    describe_key_briefly();
    return LISP_UNSPECIFIED;
  }

  Lisp target_arg = (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj))
                        ? LISP_UNDEFINED
                        : buffer_obj;
  Buffer *target = buffer_arg("describe-key-briefly", 3, target_arg);

  char *report = NULL;
  size_t length = 0, capacity = 0;
  Lisp entries = key_list;
  if (lisp_is_string(entries)) {
    entries = lisp_list_1(entries);
  }
  while (lisp_is_pair(entries)) {
    Lisp entry = lisp_car(entries);
    Lisp sequence = entry;
    if (lisp_is_pair(entry))
      sequence = lisp_car(entry);
    if (lisp_is_symbol(sequence))
      sequence = lisp_symbol_to_string(sequence);
    if (lisp_is_string(sequence)) {
      char *notation = lisp_to_locale_string(sequence);
      KeyChordBinding *binding = NULL;
      if (target && target->keymap)
        binding = keychord_find_binding(target->keymap, notation);
      if (!binding)
        binding = keychord_find_binding(&keymap, notation);
      char *command = describe_binding_command_name(binding);

      size_t needed = strlen(notation) + strlen(command) + 32;
      if (length + needed + 1 > capacity) {
        size_t next = capacity ? capacity * 2 : 256;
        while (next < length + needed + 1)
          next *= 2;
        char *grown = realloc(report, next);
        if (!grown) {
          free(notation);
          free(command);
          free(report);
          return LISP_NIL;
        }
        report = grown;
        capacity = next;
      }
      length += (size_t)snprintf(report + length, capacity - length,
                                 "%s runs the command %s%s", notation, command,
                                 lisp_is_pair(lisp_cdr(entries)) ? "\n" : "");
      free(notation);
      free(command);
    }
    entries = lisp_cdr(entries);
  }

  if (!report)
    report = strdup("");
  bool false_insert = lisp_is_int(insert_flag) && lisp_c_int(insert_flag) == 0;
  bool should_insert = !LISP_UNBOUND_P(insert_flag) &&
                       lisp_is_true(insert_flag) && !false_insert;
  if (should_insert && target) {
    Buffer *saved = current_buffer;
    current_buffer = target;
    insert(report);
    current_buffer = saved;
  } else {
    message("%s", report);
  }
  free(report);
  return LISP_UNSPECIFIED;
}

static void lisp_describe_key_briefly_native(void) { describe_key_briefly(); }

static const char *lisp_describe_key_briefly_doc =
    "Print the name of the functions KEY-LIST invokes.\n"
    "KEY-LIST is a list of pairs (SEQ . RAW-SEQ) of key sequences, where\n"
    "RAW-SEQ is the untranslated form of the key sequence SEQ.\n"
    "If INSERT (the prefix arg) is non-nil, insert the message in the buffer.\n"
    "\n"
    "While reading KEY-LIST interactively, this command temporarily enables\n"
    "menu items or tool-bar buttons that are disabled to allow getting help\n"
    "on them.\n"
    "\n"
    "BUFFER is the buffer in which to lookup those keys; it defaults to the\n"
    "current buffer.";

DEFINE_MONAD_COMMAND(
    lisp_describe_face, describe_face,
    "Display the properties of face FACE and a sample rendered with it."
    "Interactively, read the face name with completion and preview each"
    "candidate using that face.");

DEFINE_MONAD_COMMAND(
    lisp_describe_variable, describe_variable,
    "Display the full documentation and current value of a variable."
    "Interactively, read the variable name with completion.");

DEFINE_MONAD_COMMAND(lisp_exit_recursive_edit, exit_recursive_edit,
                     "Exit from the innermost recursive edit or minibuffer.");

// Query functions
static Lisp lisp_buffer_size_current(void);

static int64_t native_point(void) { return (int64_t)current_buffer->pt; }
static int64_t native_point_min(void) { return 0; }
static int64_t native_point_max(void) {
  return current_buffer ? (int64_t)rope_char_length(current_buffer->rope) : 0;
}
static int64_t native_mark(void) {
  return (int64_t)current_buffer->region.mark;
}
static int64_t native_current_column(void) { return (int64_t)current_column(); }

static Lisp lisp_point(void) { return lisp_int(native_point()); }

static Lisp lisp_point_min(void) { return lisp_int(native_point_min()); }

static Lisp lisp_point_max(void) { return lisp_int(native_point_max()); }

static Lisp lisp_mark(void) { return lisp_int(native_mark()); }

static Lisp lisp_mark_active_p(void) {
  return lisp_from_bool(current_buffer->region.active);
}

static Lisp lisp_current_column(void) {
  return lisp_int(native_current_column());
}

static Lisp lisp_line_beginning_position(Lisp n_lisp) {
  int n = 1; // Default to 1

  if (!LISP_UNBOUND_P(n_lisp) && !lisp_is_false(n_lisp)) {
    if (!lisp_is_integer(n_lisp)) {
      lisp_wrong_type_arg("line-beginning-position", 1, n_lisp);
    }
    n = lisp_to_int(n_lisp);
  }

  return lisp_from_size_t(line_beginning_position(n));
}

static Lisp lisp_line_end_position(Lisp n_lisp) {
  int n = 1; // Default to 1

  if (!LISP_UNBOUND_P(n_lisp) && !lisp_is_false(n_lisp)) {
    if (!lisp_is_integer(n_lisp)) {
      lisp_wrong_type_arg("line-end-position", 1, n_lisp);
    }
    n = lisp_to_int(n_lisp);
  }

  return lisp_from_size_t(line_end_position(n));
}

// arg

static Lisp lisp_prefix_numeric_value(Lisp raw) {
  PrefixArg argument;
  if (!prefix_arg_from_lisp(raw, &argument))
    lisp_wrong_type_arg("prefix-numeric-value", 1, raw);
  return lisp_from_int(argument.kind ? argument.value : 1);
}

static Lisp lisp_universal_argument(void) {
  universal_argument();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_negative_argument(void) {
  negative_argument();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_digit_argument(void) {
  digit_argument(last_notation);
  return LISP_UNSPECIFIED;
}

// Eval

static Lisp lisp_eval_last_sexp(Lisp arg) {
  PrefixArg prefix;
  prefix_arg_scope_begin(&prefix, arg, "eval-last-sexp");
  eval_last_sexp();
  prefix_arg_scope_end(&prefix);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_eval_print_last_sexp(Lisp arg) {
  PrefixArg prefix;
  prefix_arg_scope_begin(&prefix, arg, "eval-print-last-sexp");
  insert("\n");
  /* eval_last_sexp owns the one evaluator-output boundary: it captures the
   * REPL printer once and inserts the result here. A second pipe around
   * that call was redundant, obscured the result path, and could deadlock
   * on large printed values. */
  eval_last_sexp_print_value = true;
  eval_last_sexp();
  eval_last_sexp_print_value = false;
  insert("\n");
  prefix_arg_scope_end(&prefix);
  return LISP_UNSPECIFIED;
}

static char *lisp_eval_print_last_sexp_doc =
    "Evaluate the expression before point and print its value in the current "
    "buffer.";

static Lisp lisp_eval_buffer(void) {
  eval_buffer();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_eval_region(void) {
  eval_region();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_hide_cursor(void) {
  hideCursor();
  lisp_c_define("pointer-visible", LISP_NIL);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_show_cursor(void) {
  showCursor();
  lisp_c_define("pointer-visible", LISP_T);
  return LISP_UNSPECIFIED;
}

// Buffer content access
static Lisp lisp_buffer_substring(Lisp start, Lisp end) {
  if (!lisp_is_integer(start) || !lisp_is_integer(end)) {
    lisp_wrong_type_arg("buffer-substring", 0, LISP_NIL);
  }

  size_t start_pos = lisp_to_size_t(start);
  size_t end_pos = lisp_to_size_t(end);

  if (start_pos > end_pos || end_pos > rope_char_length(current_buffer->rope)) {
    lisp_out_of_range("buffer-substring", end);
  }

  size_t len = end_pos - start_pos;
  char *str = buffer_substring_c(current_buffer, start_pos, len);
  if (!str)
    lisp_out_of_range("buffer-substring", end);

  Lisp result = lisp_from_locale_string(str);
  free(str);
  return result;
}

static Lisp lisp_char_after(Lisp pos) {
  size_t p;

  if (lisp_is_integer(pos)) {
    p = lisp_to_size_t(pos);
  } else {
    p = current_buffer->pt;
  }

  if (p >= rope_char_length(current_buffer->rope)) {
    return LISP_NIL;
  }

  return lisp_from_uint32(rope_char_at(current_buffer->rope, p));
}

static Lisp lisp_char_before(Lisp pos) {
  size_t p;

  if (lisp_is_integer(pos)) {
    p = lisp_to_size_t(pos);
  } else {
    p = current_buffer->pt;
  }

  if (p == 0) {
    return LISP_NIL;
  }

  return lisp_from_uint32(rope_char_at(current_buffer->rope, p - 1));
}

static bool lisp_symbol_character(uint32_t character) {
  if (character == 0)
    return false;
  if (character > 0x7f)
    return true;
  if (isalnum((unsigned char)character))
    return true;
  return strchr("_+-*/?!<>=:$%&~^.#@,", (int)character) != NULL;
}

static Lisp lisp_symbol_at_point(void) {
  if (!current_buffer)
    return LISP_NIL;
  size_t length = rope_char_length(current_buffer->rope);
  size_t point = current_buffer->pt;
  size_t start = point;
  size_t end = point;
  if (start < length &&
      lisp_symbol_character(rope_char_at(current_buffer->rope, start))) {
    end++;
  } else if (start > 0 && lisp_symbol_character(
                              rope_char_at(current_buffer->rope, start - 1))) {
    start--;
    end = point;
  } else {
    return LISP_NIL;
  }
  while (start > 0 &&
         lisp_symbol_character(rope_char_at(current_buffer->rope, start - 1)))
    start--;
  while (end < length &&
         lisp_symbol_character(rope_char_at(current_buffer->rope, end)))
    end++;
  char *name = buffer_substring_c(current_buffer, start, end - start);
  if (!name)
    lisp_errorf("symbol-at-point", "out of memory");
  Lisp symbol = lisp_from_locale_symbol(name);
  free(name);
  return symbol;
}

static Lisp lisp_message(Lisp fmt, Lisp rest) {
  if (LISP_UNBOUND_P(fmt))
    return LISP_UNSPECIFIED;
  Lisp text = format_message("message", fmt, rest);
  message("%s", lisp_c_string(text));
  return text;
}

static Lisp lisp_message_with_text_property(Lisp text, Lisp prop, Lisp value) {
  if (!lisp_is_string(text))
    lisp_wrong_type_arg("message-with-text-property", 1, text);
  if (!lisp_is_symbol(prop))
    lisp_wrong_type_arg("message-with-text-property", 2, prop);

  char *text_c = lisp_to_locale_string(text);
  if (!text_c)
    return LISP_NIL;
  message_with_text_property(text_c, prop, value);
  free(text_c);
  return lisp_own(text);
}

static Lisp lisp_message_apply_text_property_range(Lisp start, Lisp end,
                                                   Lisp prop, Lisp value) {
  if (!lisp_is_integer(start) || !lisp_is_integer(end) ||
      lisp_to_int(start) < 0 || lisp_to_int(end) < 0)
    lisp_wrong_type_arg("message-apply-text-property-range", 1, start);
  if (!lisp_is_symbol(prop))
    lisp_wrong_type_arg("message-apply-text-property-range", 3, prop);
  message_apply_text_property_range((size_t)lisp_to_int(start),
                                    (size_t)lisp_to_int(end), prop, value);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_current_command_key(void) {
  return lisp_from_locale_string(last_notation ? last_notation : "");
}

// Variable lookup that reports "unbound" instead of throwing, unlike
// lisp_c_lookup.  The lisp_get_* accessors below promise a default value when a
// variable does not exist — a promise lisp_c_lookup silently broke, which only
// went unnoticed because init.mon happened to define everything the C code
// reads.  Batch mode runs without an init file and hits the real semantics.
static bool skip_user_init_file = false;

void lisp_set_no_init_file(bool no_init_file) {
  skip_user_init_file = no_init_file;
}

static Lisp lookup_variable_or_false(const char *name) {
  Lisp var =
      lisp_module_variable(lisp_current_module(), lisp_from_utf8_symbol(name));
  return lisp_is_true(var) ? var : LISP_NIL;
}

/* A handful of scalar image variables sit on the render/input boundary.  A
 * generic image read crosses the live-evaluator reflection ABI and performs
 * an environment lookup plus host-global resolution; doing that for every
 * key made cursor blinking, pointer policy, and text scaling dominate the
 * command loop.  Keep a coherent host mirror for these immutable-shape
 * scalars.  `setq-impl` updates it, while the first read populates it from
 * the image. */
static bool hot_blink_cursor_mode;
static bool hot_blink_cursor_mode_valid;
static bool hot_pointer_policy;
static bool hot_pointer_policy_valid;
static bool hot_pointer_visible = true;
static bool hot_pointer_visible_valid = true;
static bool hot_make_pointer_invisible;
static bool hot_make_pointer_invisible_valid;
static bool hot_electric_pair_mode;
static bool hot_electric_pair_mode_valid;
static bool hot_delete_selection_mode;
static bool hot_delete_selection_mode_valid;
static size_t hot_undo_limit;
static bool hot_undo_limit_valid;
static size_t hot_undo_strong_limit;
static bool hot_undo_strong_limit_valid;
static size_t hot_undo_outer_limit;
static bool hot_undo_outer_limit_valid;
static int hot_global_text_scale;
static bool hot_global_text_scale_valid;
static bool hot_underline_at_descent_line;
static bool hot_underline_at_descent_line_valid;
static bool hot_use_underline_position_properties;
static bool hot_use_underline_position_properties_valid;
static int hot_underline_minimum_offset;
static bool hot_underline_minimum_offset_valid;
static bool hot_stretch_cursor;
static bool hot_stretch_cursor_valid;
static bool hot_cursor_in_non_selected_windows;
static bool hot_cursor_in_non_selected_windows_valid;
static bool hot_transient_mark_mode;
static bool hot_transient_mark_mode_valid;
static bool hot_visible_mark_mode;
static bool hot_visible_mark_mode_valid;
static bool hot_crystal_point_mode;
static bool hot_crystal_point_mode_valid;
static size_t hot_blink_cursor_blinks;
static bool hot_blink_cursor_blinks_valid;
static size_t hot_next_screen_context_lines;
static bool hot_next_screen_context_lines_valid;
static float hot_blink_cursor_interval;
static bool hot_blink_cursor_interval_valid;
static float hot_blink_cursor_delay;
static bool hot_blink_cursor_delay_valid;
static bool hot_wide_newline_cursor;
static bool hot_wide_newline_cursor_valid;
static bool hot_indicate_empty_lines;
static bool hot_indicate_empty_lines_valid;
static uint64_t scalar_reflection_reads;

typedef struct {
  const char *name;
  const void *address;
  size_t size;
  int kind;
} NativeScalarSlot;

static NativeScalarSlot native_scalar_slots[] = {
    {"next-screen-context-lines", NULL, 0, 0},
    {"underline-at-descent-line", NULL, 0, 0},
    {"use-underline-position-properties", NULL, 0, 0},
    {"underline-minimum-offset", NULL, 0, 0},
    {"stretch-cursor", NULL, 0, 0},
    {"cursor-in-non-selected-windows", NULL, 0, 0},
    {"transient-mark-mode", NULL, 0, 0},
    {"visible-mark-mode", NULL, 0, 0},
    {"crystal-point-mode", NULL, 0, 0},
    {"blink-cursor-blinks", NULL, 0, 0},
    {"blink-cursor-interval", NULL, 0, 0},
    {"blink-cursor-delay", NULL, 0, 0},
    {"wide-newline-cursor", NULL, 0, 0},
    {"indicate-empty-lines", NULL, 0, 0},
};

static NativeScalarSlot *native_scalar_slot(const char *name) {
  if (!name)
    return NULL;
  for (size_t i = 0;
       i < sizeof(native_scalar_slots) / sizeof(native_scalar_slots[0]); ++i) {
    NativeScalarSlot *slot = &native_scalar_slots[i];
    if ((slot->name == name || strcmp(slot->name, name) == 0) && slot->address)
      return slot;
  }
  return NULL;
}

static bool native_scalar_bool(const char *name, bool *result) {
  NativeScalarSlot *slot = native_scalar_slot(name);
  if (!slot || !result)
    return false;
  *result =
      glemax_monad_image_cell_true(slot->address, slot->size, slot->kind);
  return true;
}

static bool native_scalar_number(const char *name, double *result) {
  NativeScalarSlot *slot = native_scalar_slot(name);
  return slot && result &&
         glemax_monad_image_cell_number(slot->address, slot->size, slot->kind,
                                        result);
}

static bool native_scalar_int(const char *name, int *result) {
  double number;
  if (!native_scalar_number(name, &number) || !result)
    return false;
  *result = (int)number;
  return true;
}

static bool native_scalar_size(const char *name, size_t *result) {
  int value = 0;
  if (!native_scalar_int(name, &value) || !result || value < 0)
    return false;
  *result = (size_t)value;
  return true;
}

static bool native_scalar_float(const char *name, float *result) {
  double number;
  if (!native_scalar_number(name, &number) || !result)
    return false;
  *result = (float)number;
  return true;
}

static void lisp_prime_native_scalar_cache(void) {
  GlemaxMonadImage *image = lisp_monad_image();
  if (!image)
    return;
  for (size_t i = 0;
       i < sizeof(native_scalar_slots) / sizeof(native_scalar_slots[0]); ++i) {
    NativeScalarSlot *slot = &native_scalar_slots[i];
    (void)glemax_monad_image_binding_scalar(image, slot->name, &slot->address,
                                            &slot->size, &slot->kind);
  }
}

void lisp_hot_scalar_update(const char *name, Lisp value);

void lisp_reset_scalar_read_profile(void) { scalar_reflection_reads = 0; }

uint64_t lisp_scalar_reflection_reads(void) { return scalar_reflection_reads; }

static void lisp_hot_scalar_default_bool(const char *name, bool value) {
  lisp_hot_scalar_update(name, value ? LISP_T : LISP_NIL);
}

static void lisp_hot_scalar_default_int(const char *name, int value) {
  Lisp boxed = lisp_int(value);
  lisp_hot_scalar_update(name, boxed);
  lisp_drop(&boxed);
}

static void lisp_hot_scalar_default_size(const char *name, size_t value) {
  Lisp boxed = lisp_from_size_t(value);
  lisp_hot_scalar_update(name, boxed);
  lisp_drop(&boxed);
}

static void lisp_hot_scalar_default_float(const char *name, float value) {
  Lisp boxed = lisp_float(value);
  lisp_hot_scalar_update(name, boxed);
  lisp_drop(&boxed);
}

void lisp_hot_scalar_update(const char *name, Lisp value) {
  if (!name || !value)
    return;
  if (strcmp(name, "blink-cursor-mode--enabled") == 0) {
    hot_blink_cursor_mode = lisp_true_p(value);
    hot_blink_cursor_mode_valid = true;
  } else if (strcmp(name, "make-pointer-invisible-on-keychords") == 0) {
    hot_pointer_policy = lisp_true_p(value);
    hot_pointer_policy_valid = true;
  } else if (strcmp(name, "pointer-visible") == 0) {
    hot_pointer_visible = lisp_true_p(value);
    hot_pointer_visible_valid = true;
  } else if (strcmp(name, "make-pointer-invisible") == 0) {
    hot_make_pointer_invisible = lisp_true_p(value);
    hot_make_pointer_invisible_valid = true;
  } else if (strcmp(name, "electric-pair-mode") == 0) {
    hot_electric_pair_mode = lisp_true_p(value);
    hot_electric_pair_mode_valid = true;
  } else if (strcmp(name, "delete-selection-mode") == 0) {
    hot_delete_selection_mode = lisp_true_p(value);
    hot_delete_selection_mode_valid = true;
  } else if (strcmp(name, "undo-limit") == 0 && lisp_is_integer(value)) {
    hot_undo_limit = lisp_to_size_t(value);
    hot_undo_limit_valid = true;
  } else if (strcmp(name, "undo-strong-limit") == 0 && lisp_is_integer(value)) {
    hot_undo_strong_limit = lisp_to_size_t(value);
    hot_undo_strong_limit_valid = true;
  } else if (strcmp(name, "undo-outer-limit") == 0 && lisp_is_integer(value)) {
    hot_undo_outer_limit = lisp_to_size_t(value);
    hot_undo_outer_limit_valid = true;
  } else if (strcmp(name, "global-text-scale-mode-amount") == 0) {
    if (lisp_is_integer(value)) {
      hot_global_text_scale = lisp_to_int(value);
      hot_global_text_scale_valid = true;
    }
  } else if (strcmp(name, "underline-at-descent-line") == 0) {
    hot_underline_at_descent_line = lisp_true_p(value);
    hot_underline_at_descent_line_valid = true;
  } else if (strcmp(name, "use-underline-position-properties") == 0) {
    hot_use_underline_position_properties = lisp_true_p(value);
    hot_use_underline_position_properties_valid = true;
  } else if (strcmp(name, "underline-minimum-offset") == 0 &&
             lisp_is_integer(value)) {
    hot_underline_minimum_offset = lisp_to_int(value);
    hot_underline_minimum_offset_valid = true;
  } else if (strcmp(name, "stretch-cursor") == 0) {
    hot_stretch_cursor = lisp_true_p(value);
    hot_stretch_cursor_valid = true;
  } else if (strcmp(name, "cursor-in-non-selected-windows") == 0) {
    hot_cursor_in_non_selected_windows = lisp_true_p(value);
    hot_cursor_in_non_selected_windows_valid = true;
  } else if (strcmp(name, "transient-mark-mode") == 0) {
    hot_transient_mark_mode = lisp_true_p(value);
    hot_transient_mark_mode_valid = true;
  } else if (strcmp(name, "visible-mark-mode") == 0) {
    hot_visible_mark_mode = lisp_true_p(value);
    hot_visible_mark_mode_valid = true;
  } else if (strcmp(name, "crystal-point-mode") == 0) {
    hot_crystal_point_mode = lisp_true_p(value);
    hot_crystal_point_mode_valid = true;
  } else if (strcmp(name, "blink-cursor-blinks") == 0 &&
             lisp_is_integer(value)) {
    hot_blink_cursor_blinks = lisp_to_size_t(value);
    hot_blink_cursor_blinks_valid = true;
  } else if (strcmp(name, "next-screen-context-lines") == 0 &&
             lisp_is_integer(value)) {
    hot_next_screen_context_lines = lisp_to_size_t(value);
    hot_next_screen_context_lines_valid = true;
  } else if (strcmp(name, "blink-cursor-interval") == 0 &&
             lisp_is_real(value)) {
    hot_blink_cursor_interval = (float)lisp_to_double(value);
    hot_blink_cursor_interval_valid = true;
  } else if (strcmp(name, "blink-cursor-delay") == 0 && lisp_is_real(value)) {
    hot_blink_cursor_delay = (float)lisp_to_double(value);
    hot_blink_cursor_delay_valid = true;
  } else if (strcmp(name, "wide-newline-cursor") == 0) {
    hot_wide_newline_cursor = lisp_true_p(value);
    hot_wide_newline_cursor_valid = true;
  } else if (strcmp(name, "indicate-empty-lines") == 0) {
    hot_indicate_empty_lines = lisp_true_p(value);
    hot_indicate_empty_lines_valid = true;
  }
}

bool lisp_get_bool(const char *name, bool default_value) {
  bool native_value = false;
  if (native_scalar_bool(name, &native_value))
    return native_value;
  if (name && strcmp(name, "blink-cursor-mode--enabled") == 0 &&
      hot_blink_cursor_mode_valid)
    return hot_blink_cursor_mode;
  if (name && strcmp(name, "make-pointer-invisible-on-keychords") == 0 &&
      hot_pointer_policy_valid)
    return hot_pointer_policy;
  if (name && strcmp(name, "pointer-visible") == 0 && hot_pointer_visible_valid)
    return hot_pointer_visible;
  if (name && strcmp(name, "make-pointer-invisible") == 0 &&
      hot_make_pointer_invisible_valid)
    return hot_make_pointer_invisible;
  if (name && strcmp(name, "electric-pair-mode") == 0 &&
      hot_electric_pair_mode_valid)
    return hot_electric_pair_mode;
  if (name && strcmp(name, "delete-selection-mode") == 0 &&
      hot_delete_selection_mode_valid)
    return hot_delete_selection_mode;
  if (name && strcmp(name, "underline-at-descent-line") == 0 &&
      hot_underline_at_descent_line_valid)
    return hot_underline_at_descent_line;
  if (name && strcmp(name, "use-underline-position-properties") == 0 &&
      hot_use_underline_position_properties_valid)
    return hot_use_underline_position_properties;
  if (name && strcmp(name, "stretch-cursor") == 0 && hot_stretch_cursor_valid)
    return hot_stretch_cursor;
  if (name && strcmp(name, "cursor-in-non-selected-windows") == 0 &&
      hot_cursor_in_non_selected_windows_valid)
    return hot_cursor_in_non_selected_windows;
  if (name && strcmp(name, "transient-mark-mode") == 0 &&
      hot_transient_mark_mode_valid)
    return hot_transient_mark_mode;
  if (name && strcmp(name, "visible-mark-mode") == 0 &&
      hot_visible_mark_mode_valid)
    return hot_visible_mark_mode;
  if (name && strcmp(name, "crystal-point-mode") == 0 &&
      hot_crystal_point_mode_valid)
    return hot_crystal_point_mode;
  if (name && strcmp(name, "wide-newline-cursor") == 0 &&
      hot_wide_newline_cursor_valid)
    return hot_wide_newline_cursor;
  if (name && strcmp(name, "indicate-empty-lines") == 0 &&
      hot_indicate_empty_lines_valid)
    return hot_indicate_empty_lines;

  scalar_reflection_reads++;
  Lisp var = lookup_variable_or_false(name);
  if (lisp_is_false(var)) {
    lisp_hot_scalar_default_bool(name, default_value);
    lisp_drop(&var);
    return default_value;
  }
  Lisp val = lisp_variable_ref(var);
  /* Script-owned values are not always host-readable through the legacy
   * reflection adapter yet.  Preserve the caller's semantic default for a
   * nil reflection result; explicit setq values update the mirror directly
   * before crossing that adapter. */
  bool image_scalar =
      name && (!strcmp(name, "blink-cursor-mode--enabled") ||
               !strcmp(name, "make-pointer-invisible-on-keychords") ||
               !strcmp(name, "make-pointer-invisible") ||
               !strcmp(name, "electric-pair-mode") ||
               !strcmp(name, "delete-selection-mode"));
  bool result = lisp_nil_p(val) ? (image_scalar ? default_value : false)
                                : lisp_true_p(val);
  if (lisp_nil_p(val))
    lisp_hot_scalar_default_bool(name, result);
  else
    lisp_hot_scalar_update(name, val);
  lisp_drop(&val);
  lisp_drop(&var);
  return result;
}

/* Typed host mirrors for the handful of booleans touched by every ordinary
 * keystroke.  Keeping this switch separate from the compatibility getter
 * avoids the generic string/name search on the native command path while
 * retaining lisp_get_bool() as the fallback for pre-bootstrap callers. */
bool lisp_hot_bool(LispHotBool name) {
  switch (name) {
  case LISP_HOT_BOOL_DELETE_SELECTION_MODE:
    return hot_delete_selection_mode_valid
               ? hot_delete_selection_mode
               : lisp_get_bool("delete-selection-mode", false);
  case LISP_HOT_BOOL_ELECTRIC_PAIR_MODE:
    return hot_electric_pair_mode_valid
               ? hot_electric_pair_mode
               : lisp_get_bool("electric-pair-mode", false);
  case LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE:
    return hot_make_pointer_invisible_valid
               ? hot_make_pointer_invisible
               : lisp_get_bool("make-pointer-invisible", true);
  case LISP_HOT_BOOL_POINTER_VISIBLE:
    return hot_pointer_visible_valid ? hot_pointer_visible
                                     : lisp_get_bool("pointer-visible", true);
  case LISP_HOT_BOOL_POINTER_POLICY:
    return hot_pointer_policy_valid
               ? hot_pointer_policy
               : lisp_get_bool("make-pointer-invisible-on-keychords", true);
  case LISP_HOT_BOOL_BLINK_CURSOR_MODE:
    if (hot_blink_cursor_mode_valid)
      return hot_blink_cursor_mode;
    {
      TRACE_SCOPE(TRACE_EDIT_CURSOR_MODE_FALLBACK);
      return lisp_get_bool("blink-cursor-mode--enabled", true);
    }
  }
  return false;
}

size_t lisp_get_size_t(const char *name, size_t default_value) {
  size_t native_value = 0;
  if (native_scalar_size(name, &native_value)) {
    if (name && strcmp(name, "next-screen-context-lines") == 0) {
      hot_next_screen_context_lines = native_value;
      hot_next_screen_context_lines_valid = true;
    }
    return native_value;
  }
  if (name && strcmp(name, "next-screen-context-lines") == 0 &&
      hot_next_screen_context_lines_valid)
    return hot_next_screen_context_lines;
  if (name && strcmp(name, "undo-limit") == 0 && hot_undo_limit_valid)
    return hot_undo_limit;
  if (name && strcmp(name, "undo-strong-limit") == 0 &&
      hot_undo_strong_limit_valid)
    return hot_undo_strong_limit;
  if (name && strcmp(name, "undo-outer-limit") == 0 &&
      hot_undo_outer_limit_valid)
    return hot_undo_outer_limit;
  if (name && strcmp(name, "blink-cursor-blinks") == 0 &&
      hot_blink_cursor_blinks_valid)
    return hot_blink_cursor_blinks;

  scalar_reflection_reads++;
  Lisp var = lookup_variable_or_false(name);
  if (lisp_is_false(var)) {
    lisp_hot_scalar_default_size(name, default_value);
    lisp_drop(&var);
    return default_value;
  }
  Lisp val = lisp_variable_ref(var);
  if (lisp_is_integer(val)) {
    size_t result = lisp_to_size_t(val);
    lisp_hot_scalar_update(name, val);
    lisp_drop(&val);
    lisp_drop(&var);
    return result;
  }
  if (name && strcmp(name, "undo-limit") == 0) {
    hot_undo_limit = default_value;
    hot_undo_limit_valid = true;
  } else if (name && strcmp(name, "undo-strong-limit") == 0) {
    hot_undo_strong_limit = default_value;
    hot_undo_strong_limit_valid = true;
  } else if (name && strcmp(name, "undo-outer-limit") == 0) {
    hot_undo_outer_limit = default_value;
    hot_undo_outer_limit_valid = true;
  }
  lisp_hot_scalar_default_size(name, default_value);
  lisp_drop(&val);
  lisp_drop(&var);
  return default_value;
}

int lisp_get_int(const char *name, int default_value) {
  int native_value = 0;
  if (native_scalar_int(name, &native_value))
    return native_value;
  if (name && strcmp(name, "global-text-scale-mode-amount") == 0 &&
      hot_global_text_scale_valid)
    return hot_global_text_scale;
  if (name && strcmp(name, "underline-minimum-offset") == 0 &&
      hot_underline_minimum_offset_valid)
    return hot_underline_minimum_offset;

  scalar_reflection_reads++;
  Lisp var = lookup_variable_or_false(name);
  if (lisp_is_false(var)) {
    lisp_hot_scalar_default_int(name, default_value);
    lisp_drop(&var);
    return default_value;
  }
  Lisp val = lisp_variable_ref(var);
  if (lisp_is_integer(val)) {
    int result = lisp_to_int(val);
    lisp_hot_scalar_update(name, val);
    lisp_drop(&val);
    lisp_drop(&var);
    return result;
  }
  /* A migrated image binding may be discoverable through reflection while
   * its value is not host-readable yet.  For the render scalar, the
   * declared/default value is zero; cache that result so a missing getter
   * cannot re-enter the O(N) image enumeration on every key. */
  if (name && strcmp(name, "global-text-scale-mode-amount") == 0) {
    hot_global_text_scale = default_value;
    hot_global_text_scale_valid = true;
  }
  lisp_hot_scalar_default_int(name, default_value);
  lisp_drop(&val);
  lisp_drop(&var);
  return default_value;
}

void lisp_prime_hot_scalar_cache(void) {
  lisp_prime_native_scalar_cache();
  (void)lisp_get_size_t("next-screen-context-lines", 2);
  (void)lisp_get_bool("make-pointer-invisible-on-keychords", false);
  (void)lisp_get_bool("make-pointer-invisible", true);
  (void)lisp_get_bool("blink-cursor-mode--enabled", true);
  (void)lisp_get_bool("electric-pair-mode", true);
  (void)lisp_get_bool("delete-selection-mode", false);
  (void)lisp_get_size_t("undo-limit", 80000);
  (void)lisp_get_size_t("undo-strong-limit", 120000);
  (void)lisp_get_size_t("undo-outer-limit", 12000000);
  (void)lisp_get_int("global-text-scale-mode-amount", 0);
  (void)lisp_get_bool("underline-at-descent-line", false);
  (void)lisp_get_bool("use-underline-position-properties", true);
  (void)lisp_get_int("underline-minimum-offset", 1);
  (void)lisp_get_bool("stretch-cursor", false);
  (void)lisp_get_bool("cursor-in-non-selected-windows", false);
  (void)lisp_get_bool("transient-mark-mode", false);
  (void)lisp_get_bool("visible-mark-mode", false);
  (void)lisp_get_bool("crystal-point-mode", false);
  (void)lisp_get_size_t("blink-cursor-blinks", 0);
  (void)lisp_get_float("blink-cursor-interval", 0.1f);
  (void)lisp_get_float("blink-cursor-delay", 0.1f);
  (void)lisp_get_bool("wide-newline-cursor", false);
  (void)lisp_get_bool("indicate-empty-lines", false);
}

float lisp_get_float(const char *name, float default_value) {
  float native_value = 0.0f;
  if (native_scalar_float(name, &native_value))
    return native_value;
  if (name && strcmp(name, "blink-cursor-interval") == 0 &&
      hot_blink_cursor_interval_valid)
    return hot_blink_cursor_interval;
  if (name && strcmp(name, "blink-cursor-delay") == 0 &&
      hot_blink_cursor_delay_valid)
    return hot_blink_cursor_delay;
  scalar_reflection_reads++;
  Lisp var = lookup_variable_or_false(name);
  if (lisp_is_false(var)) {
    lisp_hot_scalar_default_float(name, default_value);
    lisp_drop(&var);
    return default_value;
  }
  Lisp val = lisp_variable_ref(var);
  if (lisp_is_real(val)) {
    float result = (float)lisp_to_double(val);
    lisp_hot_scalar_update(name, val);
    lisp_drop(&val);
    lisp_drop(&var);
    return result;
  }
  lisp_drop(&val);
  lisp_drop(&var);
  lisp_hot_scalar_default_float(name, default_value);
  return default_value;
}

char *lisp_get_string(const char *name, const char *default_value) {
  Lisp var = lookup_variable_or_false(name);
  if (lisp_is_false(var)) {
    lisp_drop(&var);
    return default_value ? strdup(default_value) : NULL;
  }
  Lisp val = lisp_variable_ref(var);
  if (lisp_is_string(val)) {
    char *result = lisp_to_locale_string(val);
    lisp_drop(&val);
    lisp_drop(&var);
    return result;
  }
  lisp_drop(&val);
  lisp_drop(&var);
  return default_value ? strdup(default_value) : NULL;
}

// Get documentation from a Scheme procedure
static char *get_scheme_proc_documentation(Lisp proc) {
  // Try to get procedure documentation
  Lisp doc = lisp_procedure_documentation(proc);
  if (lisp_is_string(doc)) {
    return lisp_to_locale_string(doc);
  }
  return NULL;
}

Lisp lisp_keymap_global_set(Lisp notation_lisp, Lisp action_lisp) {
  if (!lisp_is_string(notation_lisp))
    lisp_wrong_type_arg("keymap-global-set", 1, notation_lisp);
  if (action_lisp && lisp_is_symbol(action_lisp)) {
    Lisp command = keymap_definition_command(action_lisp);
    Lisp bound = lisp_keymap_global_set(notation_lisp, command);
    lisp_drop(&command);
    return bound;
  }
  if (!lisp_is_procedure(action_lisp)) {
    char *bad_notation = lisp_to_locale_string(notation_lisp);
    fprintf(stderr, "keymap-global-set: non-procedure action for %s\n",
            bad_notation ? bad_notation : "<invalid notation>");
    free(bad_notation);
    return lisp_from_bool(false);
  }

  char *notation = lisp_to_locale_string(notation_lisp);
  char *description = get_scheme_proc_documentation(action_lisp);
  char *command_name = binding_name(action_lisp);
  lisp_mark_interactive_procedure(action_lisp, command_name);

  monad_value_t *monad_proc = monad_value_for_scheme_proc(action_lisp);
  LispNativeCommandAction native = NULL;
  bool result = false;
  if (command_name && lisp_native_command_action(command_name, &native))
    result = monad_proc &&
             keychord_bind_native(&keymap, notation, native, monad_proc,
                                  description, PRESS | REPEAT);
  else
    result = monad_proc && keychord_bind_monad_named(
                               &keymap, notation, monad_proc, command_name,
                               description, PRESS | REPEAT);
  if (monad_proc)
    monad_value_release(monad_proc);
  free(command_name);

  // Mirror into sub-keymaps
  const struct {
    const char *prefix;
    const char *map_var;
  } mirrors[] = {
      {"C-x 4 ", "ctl-x-4-map"},
      {"C-x 5 ", "ctl-x-5-map"},
      {"C-x ", "ctl-x-map"},
  };
  for (size_t i = 0; i < sizeof(mirrors) / sizeof(mirrors[0]); i++) {
    size_t plen = strlen(mirrors[i].prefix);
    if (strncmp(notation, mirrors[i].prefix, plen) == 0) {
      const char *suffix = notation + plen;
      Lisp map_var = lisp_c_lookup(mirrors[i].map_var);
      if (lisp_is_true(map_var)) {
        Lisp map_val = lisp_variable_ref(map_var);
        if (!lisp_is_false(map_val)) {
          KeyChordMap *map = lisp_to_keymap(map_val);
          if (map) {
            monad_value_t *monad_proc =
                monad_value_for_scheme_proc(action_lisp);
            if (monad_proc) {
              char *command_name = binding_name(action_lisp);
              keychord_bind_monad_named(map, suffix, monad_proc, command_name,
                                        description, PRESS | REPEAT);
              free(command_name);
              monad_value_release(monad_proc);
            }
          }
        }
      }
      break;
    }
  }

  free(notation);
  if (description)
    free(description);
  return lisp_from_bool(result);
}

static Lisp lisp_keymap_global_unset(Lisp notation_lisp) {
  if (!lisp_is_string(notation_lisp)) {
    lisp_wrong_type_arg("keymap-global-unset", 1, notation_lisp);
  }

  char *notation = lisp_to_locale_string(notation_lisp);
  bool result = keychord_unbind(&keymap, notation);

  free(notation);

  return lisp_from_bool(result);
}

static Lisp lisp_keychord_documentation(Lisp notation_lisp) {
  if (!lisp_is_string(notation_lisp)) {
    lisp_wrong_type_arg("keychord-documentation", 1, notation_lisp);
  }

  char *notation = lisp_to_locale_string(notation_lisp);
  KeyChordBinding *binding = keychord_find_binding(&keymap, notation);

  Lisp result;
  if (binding && binding->description) {
    result = lisp_from_locale_string(binding->description);
  } else {
    result = lisp_from_locale_string(""); // Empty string instead of #f
  }

  free(notation);
  return result;
}

static Lisp lisp_keychord_binding_command(Lisp notation_lisp) {
  if (!lisp_is_string(notation_lisp))
    lisp_wrong_type_arg("keychord-binding-command", 1, notation_lisp);

  char *notation = lisp_to_locale_string(notation_lisp);
  KeyChordBinding *binding = keychord_find_binding(&keymap, notation);
  Lisp result = LISP_NIL;
  if (binding && keychord_binding_command(binding))
    result = scheme_proc_for_monad_value(keychord_binding_command(binding));
  free(notation);
  return result;
}

static KeyChordMap *current_prefix_keymap(void);
static bool treesit_repeat_keys_down[GLFW_KEY_LAST + 1];

static void treesit_track_repeat_event(int key, int action) {
  if (key < 0 || key > GLFW_KEY_LAST)
    return;
  if (action == GLFW_REPEAT) {
    treesit_repeat_keys_down[key] = true;
    treesit_set_input_repeat_deferred(current_buffer, true);
  } else if (action == GLFW_RELEASE) {
    treesit_repeat_keys_down[key] = false;
  }
}

static void treesit_flush_released_repeat_edits(void) {
  for (size_t i = 0;
       i < sizeof treesit_repeat_keys_down / sizeof treesit_repeat_keys_down[0];
       ++i) {
    if (treesit_repeat_keys_down[i])
      return;
  }
  if (!all_buffers)
    return;
  Buffer *buffer = all_buffers;
  do {
    treesit_flush_input_repeat(buffer);
    buffer = buffer->next;
  } while (buffer && buffer != all_buffers);
}

/* Drive the same Obsidian dispatcher used by GLFW.  This is intentionally a
 * small public primitive: it gives batch tests (and Monad startup code) a way
 * to exercise the real keymap path without duplicating Obsidian's lookup and
 * chord state machine. */
static Lisp lisp_keychord_process_key_action(Lisp notation_lisp, int action,
                                             const char *subr) {
  if (!lisp_is_string(notation_lisp))
    lisp_wrong_type_arg(subr, 1, notation_lisp);
  char *notation = lisp_to_locale_string(notation_lisp);
  KeyChord chord = {0};
  bool handled = notation && parse_keychord_notation(notation, &chord);
  for (size_t i = 0; handled && i < chord.length; ++i) {
    treesit_track_repeat_event(chord.keys[i], action);
    handled =
        keychord_process_key_with_stack(chord.keys[i], action, chord.mods[i]);
  }
  if (action == GLFW_RELEASE)
    treesit_flush_released_repeat_edits();
  free(notation);
  return lisp_from_bool(handled);
}

static Lisp lisp_keychord_process_key(Lisp notation_lisp) {
  return lisp_keychord_process_key_action(notation_lisp, GLFW_PRESS,
                                          "keychord-process-key");
}

static Lisp lisp_keychord_process_key_with_action(Lisp notation_lisp,
                                                  Lisp action_lisp) {
  if (!lisp_is_int(action_lisp))
    lisp_wrong_type_arg("keychord-process-key-action", 2, action_lisp);
  int action = (int)lisp_c_int(action_lisp);
  if (action != GLFW_PRESS && action != GLFW_RELEASE && action != GLFW_REPEAT)
    lisp_errorf("keychord-process-key-action", "invalid key action");
  return lisp_keychord_process_key_action(notation_lisp, action,
                                          "keychord-process-key-action");
}

// Get all keychord bindings as an association list
static Lisp lisp_keychord_bindings(void) {
  Lisp alist = LISP_NIL;

  for (size_t i = 0; i < keymap.count; i++) {
    KeyChordBinding *binding = &keymap.bindings[i];

    Lisp key = lisp_from_locale_string(binding->notation);
    Lisp doc = binding->description
                   ? lisp_from_locale_string(binding->description)
                   : LISP_NIL;

    // Create (notation . description) pair
    Lisp pair = lisp_cons(key, doc);
    alist = lisp_cons(pair, alist);
  }

  return alist;
}

/* Return the prefix currently being collected by the native key-chord
 * dispatcher, together with the bindings which can follow it.  Keeping this
 * query beside the dispatcher is important: a Scheme implementation cannot
 * reliably reconstruct an incomplete chord from `this-command', because a
 * prefix has not selected a command yet. */
static bool keychord_prefix_matches(const KeyChord *prefix,
                                    const KeyChord *binding) {
  if (!prefix || !binding || binding->length <= prefix->length)
    return false;
  for (size_t i = 0; i < prefix->length; i++) {
    if (prefix->keys[i] != binding->keys[i] ||
        prefix->mods[i] != binding->mods[i])
      return false;
  }
  return true;
}

static char *keychord_to_notation(const KeyChord *chord) {
  char result[512] = {0};
  size_t used = 0;
  for (size_t i = 0; chord && i < chord->length; i++) {
    const char *part = key_to_notation(chord->keys[i], chord->mods[i]);
    int written = snprintf(result + used, sizeof(result) - used, "%s%s",
                           used ? " " : "", part);
    if (written < 0 || (size_t)written >= sizeof(result) - used)
      return strdup("");
    used += (size_t)written;
  }
  return strdup(result);
}

static KeyChordMap *current_prefix_keymap(void) {
  KeyChordMap *override = keymap_get_overriding();
  if (override && override->current_chord.length)
    return override;

  for (size_t i = keymap_stack_count; i > 0; i--) {
    KeyChordMap *map = keymap_stack[i - 1];
    if (map && map->current_chord.length)
      return map;
  }

  return keymap.current_chord.length ? &keymap : NULL;
}

static Lisp lisp_keychord_current_prefix_bindings(void) {
  KeyChordMap *map = current_prefix_keymap();
  if (!map)
    return LISP_NIL;

  char *prefix = keychord_to_notation(&map->current_chord);
  Lisp entries = LISP_NIL;

  for (size_t i = map->count; i > 0; i--) {
    KeyChordBinding *binding = &map->bindings[i - 1];
    if (!keychord_prefix_matches(&map->current_chord, &binding->chord))
      continue;

    /* The next event is the first chord after the collected prefix. */
    KeyChord next = {0};
    next.keys[0] = binding->chord.keys[map->current_chord.length];
    next.mods[0] = binding->chord.mods[map->current_chord.length];
    next.length = 1;
    char *key = keychord_to_notation(&next);
    char *description = describe_binding_command_name(binding);

    bool is_prefix = false;
    for (size_t j = 0; j < map->count; j++) {
      KeyChordBinding *other = &map->bindings[j];
      if (other->chord.length <= map->current_chord.length + 1)
        continue;
      bool same_next =
          keychord_prefix_matches(&map->current_chord, &other->chord);
      if (same_next &&
          other->chord.keys[map->current_chord.length] == next.keys[0] &&
          other->chord.mods[map->current_chord.length] == next.mods[0]) {
        is_prefix = true;
        break;
      }
    }

    Lisp entry = lisp_list_3(lisp_from_locale_string(key),
                             lisp_from_locale_string(description),
                             lisp_from_bool(is_prefix));
    entries = lisp_cons(entry, entries);
    free(key);
    free(description);
  }

  Lisp result = lisp_cons(lisp_from_locale_string(prefix), entries);
  free(prefix);
  return result;
}

static Window *which_key_window_for_buffer(Window *window, Buffer *buffer) {
  if (!window || !buffer)
    return NULL;
  if (!window->left && !window->right)
    return window->buffer == buffer ? window : NULL;
  Window *found = which_key_window_for_buffer(window->left, buffer);
  return found ? found : which_key_window_for_buffer(window->right, buffer);
}

bool lisp_which_key_dispatch_command(Buffer *popup, size_t position) {
  if (!popup)
    return false;
  Lisp property = lisp_from_utf8_symbol("which-key-command");
  Lisp name_value = get_text_property(popup, position, property);
  lisp_drop(&property);
  char *name = NULL;
  if (lisp_is_symbol(name_value)) {
    const char *symbol_name = lisp_symbol_name(name_value);
    name = symbol_name ? strdup(symbol_name) : NULL;
  } else if (lisp_is_string(name_value)) {
    name = lisp_to_locale_string(name_value);
  }
  if (!name) {
    lisp_drop(&name_value);
    return false;
  }
  lisp_drop(&name_value);
  bool found = false;
  Lisp command = lisp_lookup_canonical_command(name, &found);
  bool interactive = found && lisp_is_true(lisp_commandp(command));
  if (!interactive) {
    lisp_drop(&command);
    command = lisp_lookup(name, &found);
    interactive = found && lisp_is_true(lisp_commandp(command));
  }
  free(name);
  if (!interactive) {
    lisp_drop(&command);
    return false;
  }

  /* A click selects the popup window before dispatch. Restore the originating
   * Dired/source window first so interactive commands observe the same buffer
   * and point they would have received from the key sequence. */
  Lisp source_symbol = lisp_from_utf8_symbol("which-key--source-buffer");
  Lisp source_object = lisp_symbol_value(source_symbol, &found);
  lisp_drop(&source_symbol);
  Buffer *source = found ? lisp_to_buffer(source_object) : NULL;
  lisp_drop(&source_object);
  if (source) {
    Window *source_window =
        selected_frame
            ? which_key_window_for_buffer(selected_frame->wm.root, source)
            : NULL;
    if (source_window) {
      Window *selected = selected_frame->wm.selected;
      if (selected && selected != source_window) {
        selected->point = current_buffer ? current_buffer->pt : selected->point;
        selected->is_selected = false;
        source_window->is_selected = true;
        selected_frame->wm.selected = source_window;
      }
      current_buffer = source_window->buffer;
      current_buffer->pt = source_window->point;
    } else {
      current_buffer = source;
    }
  }

  call_interactively(command);
  lisp_drop(&command);
  return true;
}

static Lisp lisp_which_key_call_command_at_point(void) {
  return lisp_from_bool(
      current_buffer &&
      lisp_which_key_dispatch_command(current_buffer, current_buffer->pt));
}

static char *which_key_popup_summary(char *description) {
  if (!description)
    return NULL;
  char *line_end = strpbrk(description, "\r\n");
  if (line_end)
    *line_end = '\0';

  for (char *cursor = description; *cursor; cursor++) {
    if ((*cursor == '.' || *cursor == '!' || *cursor == '?') &&
        (cursor[1] == '\0' || cursor[1] == ' ' || cursor[1] == '\t')) {
      cursor[1] = '\0';
      break;
    }
  }

  /* Keep a single readable annotation even for unusually long first lines.
   * Count UTF-8 leading bytes so truncation never splits a codepoint. */
  size_t characters = 0;
  for (char *cursor = description; *cursor; cursor++) {
    if (((unsigned char)*cursor & 0xc0) == 0x80)
      continue;
    if (characters == 88) {
      *cursor = '\0';
      break;
    }
    characters++;
  }
  return description;
}

/* Render a which-key popup at the native keymap boundary.  The live image
 * owns the mode and command, while this small host primitive walks the real
 * Obsidian bindings so boxed Monad lists never have to be decoded by Lisp. */
static Lisp lisp_which_key_render_prefix(Lisp prefix_lisp,
                                         Lisp separator_lisp) {
  if (!lisp_is_string(prefix_lisp))
    lisp_wrong_type_arg("which-key-render-prefix", 1, prefix_lisp);
  if (!lisp_is_string(separator_lisp))
    lisp_wrong_type_arg("which-key-render-prefix", 2, separator_lisp);
  char *prefix = lisp_to_locale_string(prefix_lisp);
  char *separator = lisp_to_locale_string(separator_lisp);
  if (!prefix || !separator) {
    free(prefix);
    free(separator);
    return LISP_NIL;
  }

  Buffer *saved = current_buffer;
  Buffer *popup = get_buffer_create(" *which-key*");
  if (!popup) {
    free(prefix);
    free(separator);
    return LISP_NIL;
  }
  current_buffer = popup;
  size_t old_size = rope_char_length(popup->rope);
  if (old_size)
    lisp_delete_region(lisp_int(0), lisp_from_size_t(old_size));
  Lisp face_property = lisp_from_utf8_symbol("face");
  Lisp key_face = lisp_from_utf8_symbol("which-key-key-face");
  Lisp description_face =
      lisp_from_utf8_symbol("which-key-command-description-face");
  Lisp note_face = lisp_from_utf8_symbol("which-key-note-face");
  Lisp command_property = lisp_from_utf8_symbol("which-key-command");

  char *heading = malloc(strlen(prefix) + 2);
  if (!heading) {
    current_buffer = saved;
    lisp_drop(&face_property);
    lisp_drop(&key_face);
    lisp_drop(&description_face);
    lisp_drop(&note_face);
    lisp_drop(&command_property);
    free(prefix);
    free(separator);
    return LISP_NIL;
  }
  snprintf(heading, strlen(prefix) + 2, "%s\n", prefix);
  insert(heading);
  size_t prefix_chars = rope_byte_to_char(popup->rope, strlen(prefix));
  if (prefix_chars)
    put_text_property(popup, 0, prefix_chars, face_property, note_face);
  free(heading);

  size_t prefix_len = strlen(prefix);
  bool first_entry = true;
  size_t separator_len = strlen(separator);
  for (size_t i = 0; i < keymap.count; i++) {
    KeyChordBinding *binding = &keymap.bindings[i];
    const char *notation = binding->notation ? binding->notation : "";
    if (strncmp(notation, prefix, prefix_len) != 0 ||
        notation[prefix_len] != ' ' || notation[prefix_len + 1] == '\0')
      continue;
    const char *key = notation + prefix_len + 1;
    char *description = binding->description
                            ? strdup(binding->description)
                            : describe_binding_command_name(binding);
    if (!description)
      description = strdup("");
    which_key_popup_summary(description);
    size_t start = rope_char_length(popup->rope);
    size_t line_start_byte = rope_char_to_byte(popup->rope, start);
    size_t key_len = strlen(key);
    size_t desc_len = strlen(description);
    size_t line_len =
        key_len + separator_len + desc_len + (first_entry ? 0 : 2);
    char *line = malloc(line_len + 1);
    if (!line) {
      free(description);
      continue;
    }
    snprintf(line, line_len + 1, "%s%s%s%s", first_entry ? "" : "  ", key,
             separator, description);
    insert(line);
    size_t prefix_bytes = first_entry ? 0 : 2;
    size_t key_start = start + prefix_bytes;
    size_t key_end = rope_byte_to_char(popup->rope, line_start_byte +
                                                        prefix_bytes + key_len);
    size_t description_start = rope_byte_to_char(
        popup->rope, line_start_byte + prefix_bytes + key_len + separator_len);
    size_t description_end =
        rope_byte_to_char(popup->rope, line_start_byte + line_len);
    if (key_end > key_start)
      put_text_property(popup, key_start, key_end, face_property, key_face);
    if (description_end > description_start)
      put_text_property(popup, description_start, description_end,
                        face_property, description_face);
    first_entry = false;
    free(line);
    if (keychord_binding_command(binding)) {
      Lisp command =
          scheme_proc_for_monad_value(keychord_binding_command(binding));
      if (lisp_is_true(lisp_commandp(command)) &&
          description_end > description_start) {
        Lisp procedure_name = lisp_procedure_name(command);
        if (lisp_is_symbol(procedure_name)) {
          const char *resolved_name = lisp_symbol_name(procedure_name);
          if (resolved_name) {
            Lisp command_name_value = lisp_from_locale_symbol(resolved_name);
            put_text_property(popup, description_start, description_end,
                              command_property, command_name_value);
            lisp_drop(&command_name_value);
          }
        }
        lisp_drop(&procedure_name);
      }
      lisp_drop(&command);
    }
    free(description);
  }

  lisp_drop(&face_property);
  lisp_drop(&key_face);
  lisp_drop(&description_face);
  lisp_drop(&note_face);
  lisp_drop(&command_property);
  buffer_set(lisp_from_utf8_symbol("mode-line-format"), LISP_NIL, popup);
  buffer_set(lisp_from_utf8_symbol("truncate-lines"), LISP_T, popup);
  current_buffer = saved;
  which_key_popup_visible = true;
  free(prefix);
  free(separator);
  return get_or_make_buffer_object(popup);
}

/// BUFFER

static Lisp buffer_type;

void init_buffer_type(const char *name) {
  buffer_type = lisp_from_utf8_symbol(name);
  lisp_gc_protect_object(buffer_type);
}

Lisp get_or_make_buffer_object(Buffer *buffer) {
  return buffer ? lisp_intern_host_ref("buffer", buffer,
                                       buffer->foreign_generation)
                : lisp_own(LISP_NIL);
}

Buffer *lisp_to_buffer(Lisp object) {
  return lisp_foreign_object_ref(object, 0);
}

Lisp buffer_p(Lisp object) {
  return lisp_from_bool(LISP_IS_A_P(object, buffer_type));
}

bool buffer_live_object_p(Lisp object) {
  if (!LISP_IS_A_P(object, buffer_type))
    return false;
  Buffer *buffer = lisp_to_buffer(object);
  uint64_t generation = (uint64_t)(uintptr_t)lisp_foreign_object_ref(object, 1);
  return buffer && foreign_lifetime_is_live(buffer, generation);
}

void forget_buffer_object(Buffer *buffer) {
  if (buffer)
    foreign_lifetime_unregister(buffer, buffer->foreign_generation);
}

bool lisp_is_buffer_object(Lisp obj) { return LISP_IS_A_P(obj, buffer_type); }
Buffer *buffer_from_lisp_checked(Lisp obj) { return lisp_to_buffer(obj); }

/* Unwrap a buffer foreign object, defaulting to current_buffer when the
 * argument is omitted — the pattern of most buffer-* commands. */
static Buffer *buffer_arg(const char *subr, int argno, Lisp obj) {
  if (LISP_UNBOUND_P(obj) || lisp_is_false(obj))
    return current_buffer;
  if (!lisp_is_true(buffer_p(obj)))
    lisp_wrong_type_arg(subr, argno, obj);
  return lisp_to_buffer(obj);
}

/* Copy [start, start+len) characters of a buffer's rope into a
 * NUL-terminated malloc'd string, preserving UTF-8 bytes.  Allocating by
 * character count would truncate multibyte text, and copying character by
 * character with rope_char_at() is O(n log n) — the rope walks to a leaf
 * for every single character. */
static char *buffer_substring_c(Buffer *buf, size_t start, size_t len) {
  size_t char_len = rope_char_length(buf->rope);
  if (start > char_len)
    start = char_len;
  if (len > char_len - start)
    len = char_len - start;

  size_t byte_start = rope_char_to_byte(buf->rope, start);
  size_t nbytes = rope_char_to_byte(buf->rope, start + len) - byte_start;

  char *out = malloc(nbytes + 1);
  if (!out)
    return NULL;
  rope_copy_bytes(buf->rope, byte_start, nbytes, out, nbytes + 1);
  out[nbytes] = '\0';
  return out;
}

static size_t lisp_utf8_character_count(const char *text, size_t bytes) {
  size_t characters = 0;
  for (size_t offset = 0; offset < bytes;) {
    size_t width = utf8_char_len((uint8_t)text[offset]);
    if (!width || width > bytes - offset)
      width = 1;
    offset += width;
    characters++;
  }
  return characters;
}

static bool lisp_source_code_position(const char *text, size_t position) {
  bool in_string = false;
  bool in_comment = false;
  bool escaped = false;
  for (size_t i = 0; i < position; ++i) {
    unsigned char ch = (unsigned char)text[i];
    if (in_comment) {
      if (ch == '\n')
        in_comment = false;
    } else if (in_string) {
      if (escaped)
        escaped = false;
      else if (ch == '\\')
        escaped = true;
      else if (ch == '"')
        in_string = false;
    } else if (ch == ';') {
      in_comment = true;
    } else if (ch == '"') {
      in_string = true;
    }
  }
  return !in_string && !in_comment;
}

static char *lisp_build_symbol_regexp(Lisp symbol_lisp, Lisp regexp_lisp) {
  char *template_text = lisp_to_locale_string(regexp_lisp);
  char *symbol_text = lisp_is_symbol(symbol_lisp)
                          ? strdup(lisp_symbol_name(symbol_lisp))
                          : lisp_to_locale_string(symbol_lisp);
  if (!template_text || !symbol_text) {
    free(template_text);
    free(symbol_text);
    lisp_errorf("%buffer-search-regexp", "out of memory");
  }

  static const char *const regexp_metacharacters = "\\.^$|?*+()[]{}";
  size_t symbol_bytes = strlen(symbol_text);
  size_t quoted_bytes = symbol_bytes;
  for (size_t i = 0; i < symbol_bytes; ++i)
    if (strchr(regexp_metacharacters, symbol_text[i]))
      quoted_bytes++;
  size_t template_bytes = strlen(template_text);
  size_t placeholder_count = 0;
  for (size_t i = 0; i + 1 < template_bytes; ++i)
    if (template_text[i] == '%' && template_text[i + 1] == 's') {
      placeholder_count++;
      i++;
    }
  /* An empty symbol with no template placeholder means the caller supplied
   * a complete regexp, rather than a symbol-search template. */
  if (!placeholder_count && symbol_bytes == 0) {
    free(symbol_text);
    return template_text;
  }
  if (!placeholder_count ||
      quoted_bytes > (SIZE_MAX - template_bytes - 1) / placeholder_count) {
    free(template_text);
    free(symbol_text);
    lisp_errorf("%buffer-search-regexp",
                "regexp template must contain a valid %%s placeholder");
  }
  size_t regexp_bytes =
      template_bytes - placeholder_count * 2 + placeholder_count * quoted_bytes;
  char *regexp_text = malloc(regexp_bytes + 1);
  if (!regexp_text) {
    free(template_text);
    free(symbol_text);
    lisp_errorf("%buffer-search-regexp", "out of memory");
  }
  size_t out = 0;
  for (size_t i = 0; i < template_bytes;) {
    if (i + 1 < template_bytes && template_text[i] == '%' &&
        template_text[i + 1] == 's') {
      for (size_t j = 0; j < symbol_bytes; ++j) {
        if (strchr(regexp_metacharacters, symbol_text[j]))
          regexp_text[out++] = '\\';
        regexp_text[out++] = symbol_text[j];
      }
      i += 2;
    } else {
      regexp_text[out++] = template_text[i++];
    }
  }
  regexp_text[out] = '\0';
  free(template_text);
  free(symbol_text);
  return regexp_text;
}

/* The source-navigation options use Emacs regexp notation; the native
 * scanner uses POSIX extended regexps. Translate the overlapping operators
 * and common Lisp syntax classes without changing POSIX character classes. */
static char *lisp_translate_emacs_regexp(const char *pattern) {
  size_t length = strlen(pattern);
  if (length > (SIZE_MAX - 1) / 12)
    return NULL;
  char *translated = malloc(length * 12 + 1);
  if (!translated)
    return NULL;
  size_t out = 0;
  for (size_t i = 0; i < length;) {
    if (pattern[i] != '\\' || i + 1 >= length) {
      translated[out++] = pattern[i++];
      continue;
    }
    char next = pattern[i + 1];
    if (next == 's' && i + 2 < length) {
      char syntax = pattern[i + 2];
      const char *replacement = syntax == '-' || syntax == ' ' ? "[[:space:]]"
                                : syntax == 'w'                ? "[[:alnum:]_]"
                                : syntax == 'W'                ? "[^[:alnum:]_]"
                                                               : NULL;
      if (replacement) {
        size_t n = strlen(replacement);
        memcpy(translated + out, replacement, n);
        out += n;
        i += 3;
        continue;
      }
    }
    if ((next == '(' || next == ')' || next == '|' || next == '{' ||
         next == '}') &&
        !(next == '(' && i + 3 < length && pattern[i + 2] == '?' &&
          pattern[i + 3] == ':')) {
      translated[out++] = next;
      i += 2;
      continue;
    }
    if (next == '(' && i + 3 < length && pattern[i + 2] == '?' &&
        pattern[i + 3] == ':') {
      translated[out++] = '(';
      i += 4;
      continue;
    }
    translated[out++] = pattern[i++];
    translated[out++] = pattern[i++];
  }
  translated[out] = '\0';
  return translated;
}

/* Search BUFFER for REGEXP, optionally case-folding, starting at a character
 * position, walking backward, and returning the match boundary instead of
 * its line beginning.  RAW-TEXT bypasses the source-code filter for callers
 * such as Info, which search documentation rather than Lisp definitions. */
static Lisp lisp_buffer_search_regexp(Lisp buffer_lisp, Lisp symbol_lisp,
                                      Lisp regexp_lisp, Lisp case_fold_lisp,
                                      Lisp start_position_lisp,
                                      Lisp backward_lisp,
                                      Lisp match_position_lisp,
                                      Lisp raw_text_lisp) {
  if (!buffer_live_object_p(buffer_lisp))
    lisp_wrong_type_arg("%buffer-search-regexp", 1, buffer_lisp);
  if (!lisp_is_symbol(symbol_lisp) && !lisp_is_string(symbol_lisp))
    lisp_wrong_type_arg("%buffer-search-regexp", 2, symbol_lisp);
  size_t start_character = 0;
  if (!lisp_nil_p(start_position_lisp)) {
    if (!lisp_is_integer(start_position_lisp))
      lisp_wrong_type_arg("%buffer-search-regexp", 5, start_position_lisp);
    start_character = lisp_to_size_t(start_position_lisp);
  }
  bool backward = !lisp_nil_p(backward_lisp);
  bool return_match_position = !lisp_nil_p(match_position_lisp);
  bool raw_text = !lisp_nil_p(raw_text_lisp);
  if (lisp_is_procedure(regexp_lisp)) {
    /* Emacs find-function regexp alists may supply a search procedure. Run
     * it with the candidate buffer current and restore the caller's buffer
     * and point before returning or re-signaling its failure. */
    Buffer *buffer = lisp_to_buffer(buffer_lisp);
    Buffer *origin = current_buffer;
    size_t origin_point = origin ? origin->pt : 0;
    set_buffer(buffer);
    set_point(start_character);
    Lisp match = LISP_NIL;
    char *error = lisp_call_protected(regexp_lisp, 1, &symbol_lisp, &match);
    set_buffer(buffer);
    Lisp result = LISP_NIL;
    if (!error && !lisp_nil_p(match)) {
      Lisp position = lisp_line_beginning_position(LISP_NIL);
      result = lisp_cons(buffer_lisp, position);
      lisp_drop(&position);
    } else if (!error) {
      result = lisp_cons(buffer_lisp, LISP_NIL);
    }
    lisp_drop(&match);
    set_buffer(origin);
    if (origin)
      set_point(origin_point);
    if (error) {
      char detail[1024];
      snprintf(detail, sizeof(detail), "%s", error);
      free(error);
      lisp_errorf("%buffer-search-regexp", "%s", detail);
    }
    return result;
  }
  if (!lisp_is_string(regexp_lisp))
    lisp_wrong_type_arg("%buffer-search-regexp", 3, regexp_lisp);
  Buffer *buffer = lisp_to_buffer(buffer_lisp);
  size_t buffer_length = rope_char_length(buffer->rope);
  char *regexp_text = lisp_build_symbol_regexp(symbol_lisp, regexp_lisp);
  char *translated_regexp =
      regexp_text ? lisp_translate_emacs_regexp(regexp_text) : NULL;
  free(regexp_text);
  regexp_text = translated_regexp;
  char *text = buffer_substring_c(buffer, 0, buffer_length);
  if (!regexp_text || !text) {
    free(text);
    free(regexp_text);
    lisp_errorf("%buffer-search-regexp", "out of memory");
  }

  regex_t compiled;
  int regexp_flags = REG_EXTENDED | REG_NEWLINE;
  if (!lisp_nil_p(case_fold_lisp))
    regexp_flags |= REG_ICASE;
  int status = regcomp(&compiled, regexp_text, regexp_flags);
  if (status != 0) {
    char diagnostic[256];
    regerror(status, &compiled, diagnostic, sizeof(diagnostic));
    free(text);
    free(regexp_text);
    lisp_errorf("%buffer-search-regexp", "%s", diagnostic);
  }

  regmatch_t match;
  size_t text_length = strlen(text);
  size_t bounded_start =
      start_character < buffer_length ? start_character : buffer_length;
  size_t start_offset = 0;
  for (size_t character = 0; character < bounded_start; ++character) {
    if (start_offset >= text_length)
      break;
    size_t width = utf8_char_len((uint8_t)text[start_offset]);
    if (!width || width > text_length - start_offset)
      width = 1;
    start_offset += width;
  }
  size_t search_offset = backward ? 0 : start_offset;
  size_t match_start = 0;
  size_t match_end = 0;
  bool found = false;
  for (;;) {
    int flags = 0;
    if (search_offset > 0 && text[search_offset - 1] != '\n')
      flags |= REG_NOTBOL;
    status = regexec(&compiled, text + search_offset, 1, &match, flags);
    if (status == REG_NOMATCH)
      break;
    if (status != 0) {
      regfree(&compiled);
      free(text);
      free(regexp_text);
      lisp_errorf("%buffer-search-regexp",
                  "regular expression execution failed");
    }
    size_t candidate_start = search_offset + (size_t)match.rm_so;
    if (backward && candidate_start >= start_offset)
      break;
    if (raw_text || lisp_source_code_position(text, candidate_start)) {
      match_start = candidate_start;
      match_end = search_offset + (size_t)match.rm_eo;
      found = true;
      if (!backward)
        break;
    }
    size_t next_offset =
        backward ? candidate_start : search_offset + (size_t)match.rm_eo;
    if (next_offset <= search_offset) {
      if (search_offset >= text_length)
        break;
      size_t width = utf8_char_len((uint8_t)text[search_offset]);
      next_offset += width ? width : 1;
    } else if (backward) {
      size_t width = utf8_char_len((uint8_t)text[next_offset]);
      next_offset += width ? width : 1;
    }
    search_offset = next_offset;
  }
  if (!found) {
    regfree(&compiled);
    free(text);
    free(regexp_text);
    return lisp_cons(buffer_lisp, LISP_NIL);
  }

  size_t position_byte = backward ? match_start : match_end;
  if (!return_match_position) {
    position_byte = match_start;
    while (position_byte > 0 && text[position_byte - 1] != '\n')
      position_byte--;
  }
  size_t position = lisp_utf8_character_count(text, position_byte);
  Lisp position_lisp = lisp_from_int((int64_t)position);
  Lisp result = lisp_cons(buffer_lisp, position_lisp);
  lisp_drop(&position_lisp);
  regfree(&compiled);
  free(text);
  free(regexp_text);
  return result;
}

static Lisp lisp_file_search_regexp(Lisp filename_lisp, Lisp symbol_lisp,
                                    Lisp regexp_lisp) {
  if (!lisp_is_string(filename_lisp))
    lisp_wrong_type_arg("%file-search-regexp", 1, filename_lisp);
  if (!lisp_is_symbol(symbol_lisp) && !lisp_is_string(symbol_lisp))
    lisp_wrong_type_arg("%file-search-regexp", 2, symbol_lisp);
  if (!lisp_is_string(regexp_lisp))
    lisp_wrong_type_arg("%file-search-regexp", 3, regexp_lisp);

  char *filename = lisp_to_locale_string(filename_lisp);
  char *regexp_text = lisp_build_symbol_regexp(symbol_lisp, regexp_lisp);
  char *translated_regexp =
      regexp_text ? lisp_translate_emacs_regexp(regexp_text) : NULL;
  free(regexp_text);
  regexp_text = translated_regexp;
  if (!regexp_text) {
    free(filename);
    lisp_errorf("%file-search-regexp", "out of memory");
  }
  FILE *file = filename ? fopen(filename, "rb") : NULL;
  if (!file) {
    int error = errno;
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "%s", strerror(error));
  }
  if (fseek(file, 0, SEEK_END) != 0) {
    int error = errno;
    fclose(file);
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "%s", strerror(error));
  }
  long file_size = ftell(file);
  if (file_size < 0 || (uintmax_t)file_size >= SIZE_MAX) {
    fclose(file);
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "source file is too large");
  }
  if (fseek(file, 0, SEEK_SET) != 0) {
    int error = errno;
    fclose(file);
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "%s", strerror(error));
  }
  size_t text_bytes = (size_t)file_size;
  char *text = malloc(text_bytes + 1);
  if (!text) {
    fclose(file);
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "out of memory");
  }
  size_t read_bytes = fread(text, 1, text_bytes, file);
  int read_error = ferror(file);
  fclose(file);
  if (read_error || read_bytes != text_bytes) {
    free(text);
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "could not read source file");
  }
  text[text_bytes] = '\0';

  regex_t compiled;
  int status = regcomp(&compiled, regexp_text, REG_EXTENDED | REG_NEWLINE);
  if (status != 0) {
    char diagnostic[256];
    regerror(status, &compiled, diagnostic, sizeof(diagnostic));
    free(text);
    free(filename);
    free(regexp_text);
    lisp_errorf("%file-search-regexp", "%s", diagnostic);
  }

  regmatch_t match;
  size_t search_offset = 0;
  size_t match_start = 0;
  bool found = false;
  for (;;) {
    int flags = 0;
    if (search_offset > 0 && text[search_offset - 1] != '\n')
      flags |= REG_NOTBOL;
    status = regexec(&compiled, text + search_offset, 1, &match, flags);
    if (status == REG_NOMATCH)
      break;
    if (status != 0) {
      regfree(&compiled);
      free(text);
      free(filename);
      free(regexp_text);
      lisp_errorf("%file-search-regexp", "regular expression execution failed");
    }
    match_start = search_offset + (size_t)match.rm_so;
    if (lisp_source_code_position(text, match_start)) {
      found = true;
      break;
    }
    size_t next_offset = search_offset + (size_t)match.rm_eo;
    if (next_offset <= search_offset) {
      if (search_offset >= text_bytes)
        break;
      next_offset++;
    }
    search_offset = next_offset;
  }

  Lisp result;
  if (found) {
    size_t line_start = match_start;
    while (line_start > 0 && text[line_start - 1] != '\n')
      line_start--;
    size_t position = lisp_utf8_character_count(text, line_start);
    Lisp position_lisp = lisp_from_int((int64_t)position);
    result = lisp_cons(filename_lisp, position_lisp);
    lisp_drop(&position_lisp);
  } else {
    result = lisp_cons(filename_lisp, LISP_NIL);
  }
  regfree(&compiled);
  free(text);
  free(filename);
  free(regexp_text);
  return result;
}

static Lisp resolve_hook_function(Lisp entry) {
  if (lisp_is_procedure(entry))
    return entry;
  if (!lisp_is_symbol(entry))
    return LISP_NIL;

  bool found = false;
  Lisp fn = lisp_symbol_value(entry, &found);
  if (!found) {
    lisp_drop(&fn);
    return LISP_NIL;
  }
  return lisp_is_true(lisp_procedure_p(fn)) ? fn : LISP_NIL;
}

static const char *hook_function_name(Lisp function) {
  if (lisp_is_symbol(function))
    return lisp_symbol_name(function);
  if (lisp_is_procedure(function)) {
    const char *name = lisp_proc_name(function);
    return name && strncmp(name, "<anonymous", 10) != 0 ? name : NULL;
  }
  return NULL;
}

static bool hook_function_equal(Lisp left, Lisp right) {
  const char *left_name = hook_function_name(left);
  const char *right_name = hook_function_name(right);
  if (left_name && right_name)
    return strcmp(left_name, right_name) == 0;
  return lisp_eq(left, right);
}

static bool hook_list_contains(Lisp function, Lisp functions) {
  for (Lisp cursor = lisp_own(functions); lisp_is_pair(cursor);) {
    Lisp entry = lisp_car(cursor);
    bool matches = hook_function_equal(function, entry);
    lisp_drop(&entry);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
    if (matches) {
      lisp_drop(&cursor);
      return true;
    }
  }
  return false;
}

static Lisp hook_list_remove(Lisp function, Lisp functions) {
  Lisp reversed = lisp_own(LISP_NIL);
  for (Lisp cursor = lisp_own(functions); lisp_is_pair(cursor);) {
    Lisp entry = lisp_car(cursor);
    if (!hook_function_equal(function, entry)) {
      Lisp next = lisp_cons(entry, reversed);
      lisp_drop(&reversed);
      reversed = next;
    }
    lisp_drop(&entry);
    Lisp next = lisp_cdr(cursor);
    lisp_drop(&cursor);
    cursor = next;
  }
  Lisp result = lisp_reverse(reversed);
  lisp_drop(&reversed);
  return result;
}

/* Hook variables are compiled into Monad's image and therefore their image
 * cells are not writable through the legacy object-space `set!' bridge.  Keep
 * the mutable dispatch list in the host adapter, while resolving each entry
 * back through the live image at call time.  This preserves Lisp's symbol
 * hook convention without maintaining a second evaluator or function table. */
typedef struct HookBinding {
  char *name;
  Lisp functions;
  bool only_which_key_hide;
  struct HookBinding *next;
} HookBinding;

static HookBinding *hook_bindings;
static HookBinding *pre_command_hook_binding;
static HookBinding *post_self_insert_hook_binding;
static uint64_t post_self_insert_fast_skip_count;

void lisp_reset_hook_hotpath_profile(void) {
  post_self_insert_fast_skip_count = 0;
}

uint64_t lisp_post_self_insert_fast_skips(void) {
  return post_self_insert_fast_skip_count;
}

static HookBinding *find_hook_binding(const char *name, bool create) {
  for (HookBinding *entry = hook_bindings; entry; entry = entry->next)
    if (strcmp(entry->name, name) == 0)
      return entry;
  if (!create)
    return NULL;
  HookBinding *entry = calloc(1, sizeof(*entry));
  if (!entry)
    lisp_errorf("add-hook", "out of memory");
  entry->name = strdup(name);
  entry->functions = lisp_own(LISP_NIL);
  entry->next = hook_bindings;
  hook_bindings = entry;
  if (strcmp(name, "pre-command-hook") == 0)
    pre_command_hook_binding = entry;
  else if (strcmp(name, "post-self-insert-hook") == 0)
    post_self_insert_hook_binding = entry;
  return entry;
}

void run_scheme_hook(const char *name) {
  /* The native paren highlighter refreshes after every command, then the
   * hook's own functions run like those of any other hook. */
  if (name && strcmp(name, "post-command-hook") == 0) {
    if (show_paren_native_enabled())
      update_show_paren_native();
    else
      clear_show_paren_native();
  }
  HookBinding *binding;
  /* The shipped image deliberately initializes this hook to the empty
   * list.  Keep its absence as a pointer-state fast path: scanning every
   * host hook binding and comparing its name still costs measurable time
   * in the native self-insert command. */
  if (name && strcmp(name, "post-self-insert-hook") == 0) {
    binding = post_self_insert_hook_binding;
    if (!binding) {
      post_self_insert_fast_skip_count++;
      return;
    }
  } else if (name && strcmp(name, "pre-command-hook") == 0) {
    binding = pre_command_hook_binding;
  } else {
    binding = find_hook_binding(name, false);
  }

  bool fast_which_key_hook = name && strcmp(name, "pre-command-hook") == 0 &&
                             binding && binding->only_which_key_hide;
  if (fast_which_key_hook && !which_key_popup_visible)
    return;
  if (binding) {
    Lisp list = lisp_own(binding->functions);
    while (lisp_is_pair(list)) {
      Lisp entry = lisp_car(list);
      Lisp fn = resolve_hook_function(entry);
      if (lisp_is_true(fn)) {
        Lisp result = lisp_call_0(fn);
        lisp_drop(&result);
      }
      lisp_drop(&entry);
      Lisp next = lisp_cdr(list);
      lisp_drop(&list);
      list = next;
    }
    lisp_drop(&list);
    if (fast_which_key_hook)
      which_key_popup_visible = false;
    return;
  }
  bool found = false;
  Lisp list = lisp_lookup(name, &found);
  if (!found) {
    lisp_drop(&list);
    return;
  }
  while (lisp_is_pair(list)) {
    Lisp entry = lisp_car(list);
    Lisp fn = resolve_hook_function(entry);
    if (lisp_is_true(fn)) {
      Lisp result = lisp_call_0(fn);
      lisp_drop(&result);
    }
    lisp_drop(&entry);
    Lisp next = lisp_cdr(list);
    lisp_drop(&list);
    list = next;
  }
  lisp_drop(&list);
}

void run_scheme_hook1(const char *name, Lisp arg) {
  HookBinding *binding = find_hook_binding(name, false);
  if (binding) {
    Lisp list = lisp_own(binding->functions);
    while (lisp_is_pair(list)) {
      Lisp entry = lisp_car(list);
      Lisp fn = resolve_hook_function(entry);
      lisp_drop(&entry);
      if (lisp_is_true(fn)) {
        Lisp result = lisp_call_1(fn, arg);
        lisp_drop(&result);
      }
      Lisp next = lisp_cdr(list);
      lisp_drop(&list);
      list = next;
    }
    lisp_drop(&list);
    return;
  }
  bool found = false;
  Lisp list = lisp_lookup(name, &found);
  if (!found) {
    lisp_drop(&list);
    return;
  }
  while (lisp_is_pair(list)) {
    Lisp entry = lisp_car(list);
    Lisp fn = resolve_hook_function(entry);
    lisp_drop(&entry);
    if (lisp_is_true(fn)) {
      Lisp result = lisp_call_1(fn, arg);
      lisp_drop(&result);
    }
    Lisp next = lisp_cdr(list);
    lisp_drop(&list);
    list = next;
  }
  lisp_drop(&list);
}

void run_scheme_hook3(const char *name, Lisp first, Lisp second, Lisp third) {
  HookBinding *binding = find_hook_binding(name, false);
  if (!binding)
    return;
  Lisp functions = lisp_own(binding->functions);
  while (lisp_is_pair(functions)) {
    Lisp entry = lisp_car(functions);
    Lisp procedure = entry;
    bool owned = false;
    if (lisp_is_symbol(entry)) {
      procedure = lisp_symbol_value(entry, &owned);
      if (!owned || !lisp_is_procedure(procedure)) {
        if (owned)
          lisp_drop(&procedure);
        lisp_drop(&entry);
        Lisp rest = lisp_cdr(functions);
        lisp_drop(&functions);
        functions = rest;
        continue;
      }
    }
    if (lisp_is_procedure(procedure)) {
      LISP_PROTECT(
          hook_frame,
          {
            Lisp result = lisp_call_3(procedure, first, second, third);
            lisp_drop(&result);
          },
          { lisp_take_error(); });
    }
    if (owned)
      lisp_drop(&procedure);
    lisp_drop(&entry);
    Lisp rest = lisp_cdr(functions);
    lisp_drop(&functions);
    functions = rest;
  }
  lisp_drop(&functions);
}

/* Scheme-facing hook runner used by tests and Lisp code.  Hook entries may be
 * procedure objects or symbols naming procedures, matching Emacs' hook
 * convention. */
static Lisp lisp_run_hooks(Lisp hook_names) {
  /* Monad's typed rest parameter is exposed as a single value when a
   * variadic primitive is called with one argument.  Accept that natural
   * `(run-hooks 'foo)' shape as well as the legacy list shape. */
  if (lisp_is_symbol(hook_names)) {
    Lisp name_lisp = lisp_symbol_to_string(hook_names);
    char *name = lisp_to_locale_string(name_lisp);
    run_scheme_hook(name);
    free(name);
    return LISP_UNSPECIFIED;
  }
  while (lisp_is_pair(hook_names)) {
    Lisp hook = lisp_car(hook_names);
    if (!lisp_is_symbol(hook))
      lisp_wrong_type_arg("run-hooks", 1, hook);
    Lisp name_lisp = lisp_symbol_to_string(hook);
    char *name = lisp_to_locale_string(name_lisp);
    run_scheme_hook(name);
    free(name);
    hook_names = lisp_cdr(hook_names);
  }
  return LISP_UNSPECIFIED;
}

/* Hooks are editor state, not language primitives.  Keep their mutation on
 * the host side so native .mon code can use the same stable editor API
 * without reintroducing a Scheme compatibility library. */
/* Lisp code reads a hook through the variable of the same name, so every
 * change to the dispatch list is published there.  As in Emacs, adding to a
 * hook nobody has defined yet creates the variable. */
static void publish_hook_variable(const HookBinding *binding) {
  GlemaxMonadImage *image = lisp_monad_image();
  if (!glemax_monad_image_binding_exists(image, binding->name)) {
    char form[256];
    int length = snprintf(form, sizeof(form), "(define %s nil)", binding->name);
    if (length < 0 || (size_t)length >= sizeof(form) ||
        !lisp_monad_eval_quiet(form))
      return;
  }
  (void)glemax_monad_image_binding_set(image, binding->name,
                                       binding->functions);
}

static Lisp lisp_add_hook(Lisp hook, Lisp function) {
  if (!lisp_is_symbol(hook))
    lisp_wrong_type_arg("add-hook", 1, hook);

  HookBinding *binding = find_hook_binding(lisp_symbol_name(hook), true);
  Lisp current = lisp_own(binding->functions);
  if (lisp_is_cons(current) && hook_list_contains(function, current)) {
    lisp_drop(&current);
    return lisp_own(LISP_NIL);
  }

  Lisp next = lisp_cons(function, current);
  lisp_drop(&current);
  lisp_drop(&binding->functions);
  binding->functions = next;
  if (strcmp(binding->name, "pre-command-hook") == 0) {
    if (lisp_is_proc_named(function, "which-key-hide-popup")) {
      Lisp tail = lisp_cdr(binding->functions);
      binding->only_which_key_hide = lisp_nil_p(tail);
      lisp_drop(&tail);
    } else {
      binding->only_which_key_hide = false;
    }
  }
  publish_hook_variable(binding);
  return lisp_own(LISP_NIL);
}

static Lisp lisp_remove_hook(Lisp hook, Lisp function) {
  if (!lisp_is_symbol(hook))
    lisp_wrong_type_arg("remove-hook", 1, hook);

  HookBinding *binding = find_hook_binding(lisp_symbol_name(hook), false);
  if (!binding) {
    return lisp_own(LISP_NIL);
  }
  Lisp current = lisp_own(binding->functions);
  if (!lisp_is_cons(current)) {
    lisp_drop(&current);
    return lisp_own(LISP_NIL);
  }
  Lisp next = hook_list_remove(function, current);
  lisp_drop(&current);
  lisp_drop(&binding->functions);
  binding->functions = next;
  publish_hook_variable(binding);
  return lisp_own(LISP_NIL);
}

void finish_command(const char *name, const char *spec, const char *doc) {
  Lisp proc = lisp_variable_ref(lisp_c_lookup(name));
  if (!lisp_is_procedure(proc)) {
    lisp_drop(&proc);
    return;
  }
  /* Native commands are ordinary Monad procedures by the time bootstrap
   * reaches this point.  Publish the same metadata used by image-defined
   * commands: setting `interactive-spec' also marks the definition for
   * command completion and `commandp'. */
  lisp_set_procedure_property_x(proc, lisp_from_utf8_symbol("interactive-spec"),
                                lisp_from_utf8_string(spec));
  if (doc)
    lisp_set_procedure_property_x(proc, lisp_from_utf8_symbol("documentation"),
                                  lisp_from_utf8_string(doc));
  lisp_drop(&proc);
}

typedef struct FastSchemeProcedure {
  char *name;
  Lisp procedure; /* one image-owned reference */
  struct FastSchemeProcedure *next;
} FastSchemeProcedure;

/* Looking up a live-image closure converts the RuntimeValue into a dynamic
 * object-space procedure.  That conversion is correct but far too expensive
 * on the editor tick path (timer-note-activity/timer-event-handler run for
 * every key/frame).  Keep one stable wrapper per name; the underlying image
 * closure remains the single executable owner. */
static FastSchemeProcedure *fast_scheme_procedures;
/* A timer callback can enter a native UI operation that pumps events.  Do
 * not recursively dispatch the timer queue while its outer pass is active. */
static bool timer_event_handler_active;

static Lisp fast_scheme_procedure(const char *name) {
  if (!name)
    return LISP_NIL;
  for (FastSchemeProcedure *entry = fast_scheme_procedures; entry;
       entry = entry->next) {
    if (strcmp(entry->name, name) == 0)
      return entry->procedure; /* borrowed, valid for image lifetime */
  }

  bool found = false;
  Lisp procedure = lisp_lookup(name, &found);
  if (!found || !lisp_is_true(lisp_procedure_p(procedure))) {
    lisp_drop(&procedure);
    return LISP_NIL;
  }
  FastSchemeProcedure *entry = calloc(1, sizeof(*entry));
  if (!entry) {
    lisp_drop(&procedure);
    return LISP_NIL;
  }
  entry->name = strdup(name);
  if (!entry->name) {
    free(entry);
    lisp_drop(&procedure);
    return LISP_NIL;
  }
  entry->procedure = procedure;
  entry->next = fast_scheme_procedures;
  fast_scheme_procedures = entry;
  return entry->procedure;
}

void call_scheme_procedure(const char *name) {
  bool is_timer_event_handler =
      name && strcmp(name, "timer-event-handler") == 0;
  if (is_timer_event_handler && timer_event_handler_active)
    return;

  Lisp fn = fast_scheme_procedure(name);
  if (!lisp_is_true(lisp_procedure_p(fn)))
    return;
  if (is_timer_event_handler)
    timer_event_handler_active = true;
  /* Timer and hook dispatch runs from the GUI tick, outside the ordinary
   * batch evaluator's protected boundary.  Keep a failing live-image
   * callback local to this tick so one bad module cannot terminate Glemax;
   * the same Monad diagnostic renderer remains available to the caller. */
  Lisp result = LISP_NIL;
  char *error = lisp_call_protected(fn, 0, NULL, &result);
  if (is_timer_event_handler)
    timer_event_handler_active = false;
  if (error) {
    lisp_report_runtime_callback_error(name, error[0] ? error
                                                      : "Monad callback error");
    free(error);
  }
  lisp_drop(&result);
}

static Lisp lisp_enable_minor_mode(Lisp mode_symbol, Lisp buffer_obj) {
  if (!lisp_is_symbol(mode_symbol))
    return LISP_UNSPECIFIED;
  Buffer *buf = (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj))
                    ? current_buffer
                    : lisp_to_buffer(buffer_obj);
  enable_minor_mode(mode_symbol, buf);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_disable_minor_mode(Lisp mode_symbol, Lisp buffer_obj) {
  if (!lisp_is_symbol(mode_symbol))
    return LISP_UNSPECIFIED;
  Buffer *buf = (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj))
                    ? current_buffer
                    : lisp_to_buffer(buffer_obj);
  disable_minor_mode(mode_symbol, buf);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_minor_mode_active_p(Lisp mode_symbol, Lisp buffer_obj) {
  if (!lisp_is_symbol(mode_symbol))
    return LISP_NIL;
  Buffer *buf = (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj))
                    ? current_buffer
                    : lisp_to_buffer(buffer_obj);
  return minor_mode_active_p(mode_symbol, buf) ? LISP_T : LISP_NIL;
}

static Lisp lisp_active_minor_modes_list(Lisp buffer_obj) {
  Buffer *buf = (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj))
                    ? current_buffer
                    : lisp_to_buffer(buffer_obj);
  return lisp_own(buf->active_minor_modes);
}

static Lisp lisp_buffer_live_p(Lisp obj) {
  return lisp_from_bool(buffer_live_object_p(obj));
}

static Lisp lisp_buffer_size(Lisp buffer_obj) {
  Buffer *buf = (lisp_nil_p(buffer_obj) || LISP_UNBOUND_P(buffer_obj))
                    ? current_buffer
                    : buffer_arg("buffer-size", 1, buffer_obj);

  if (!buf) {
    return lisp_from_size_t(0);
  }

  return lisp_from_size_t(rope_char_length(buf->rope));
}

static Lisp lisp_buffer_size_current(void) {
  return current_buffer
             ? lisp_from_size_t(rope_char_length(current_buffer->rope))
             : lisp_from_size_t(0);
}

static Lisp lisp_switch_to_buffer(Lisp buf_or_name) {
  Buffer *buf = NULL;

  if (LISP_IS_A_P(buf_or_name, buffer_type)) {
    // It's a buffer foreign object
    buf = lisp_to_buffer(buf_or_name);
  } else if (lisp_is_string(buf_or_name)) {
    // It's a string name
    char *buffer_name = lisp_to_locale_string(buf_or_name);
    buf = get_buffer(buffer_name);

    if (!buf) {
      // Create new buffer if doesn't exist
      buf = buffer_create(buffer_name);
    }
    free(buffer_name);
  } else {
    lisp_wrong_type_arg("switch-to-buffer", 1, buf_or_name);
  }

  if (buf) {
    switch_to_buffer(buf);
    return LISP_T;
  }

  return LISP_NIL;
}

static Lisp lisp_kill_buffer(Lisp buffer_or_name) {
  Buffer *buf;
  if (LISP_UNBOUND_P(buffer_or_name)) {
    buf = current_buffer;
  } else if (LISP_IS_A_P(buffer_or_name, buffer_type)) {
    buf = lisp_to_buffer(buffer_or_name);
  } else if (lisp_is_string(buffer_or_name)) {
    char *name = lisp_to_locale_string(buffer_or_name);
    buf = get_buffer(name);
    free(name);
    if (!buf)
      return LISP_NIL;
  } else {
    lisp_wrong_type_arg("kill-buffer", 1, buffer_or_name);
    return LISP_NIL;
  }
  do_kill_buffer(buf);
  return LISP_T;
}

/* Quit is one native transaction: window selection changes cannot redirect
 * the buffer being killed. Preserve a frame's last ordinary window. */
static Lisp lisp_kill_buffer_and_window(void) {
  Buffer *victim = current_buffer;
  if (!victim)
    return LISP_NIL;
  Frame *saved = selected_frame;
  Frame *head = frame_ring_head();
  size_t frame_count = (size_t)live_frame_count();
  Frame **frames = calloc(frame_count, sizeof(*frames));
  if (frame_count && !frames)
    return LISP_NIL;
  Frame *frame = head;
  for (size_t i = 0; i < frame_count; ++i) {
    frames[i] = frame;
    frame = frame_next(frame);
  }
  for (size_t f = 0; f < frame_count; ++f) {
    frame = frames[f];
    Window *leaves[MAX_LEAF_WINDOWS];
    bool removed;
    do {
      removed = false;
      int count =
          collect_leaf_windows(frame->wm.root, leaves, MAX_LEAF_WINDOWS);
      for (int i = 0; i < count && frame->wm.window_count > 1; ++i) {
        if (leaves[i]->buffer != victim || is_minibuffer_window(leaves[i]))
          continue;
        select_frame(frame);
        frame->wm.selected = leaves[i];
        current_buffer = victim;
        delete_window();
        removed = true;
        break;
      }
    } while (removed);
  }
  free(frames);
  do_kill_buffer(victim);
  if (saved)
    select_frame(saved);
  return LISP_T;
}

static Lisp lisp_kill_current_buffer(void) {
  kill_current_buffer();
  return LISP_T;
}

static Lisp lisp_other_buffer(void) {
  Buffer *next = other_buffer();
  if (next) {
    return get_or_make_buffer_object(next);
  }
  return LISP_NIL;
}

static Lisp lisp_get_buffer(Lisp buffer_or_name) {
  Buffer *buf = NULL;

  if (LISP_IS_A_P(buffer_or_name, buffer_type)) {
    // It's already a buffer object - just return it
    return lisp_own(buffer_or_name);
  } else if (lisp_is_string(buffer_or_name)) {
    // It's a string name - look it up
    char *buffer_name = lisp_to_locale_string(buffer_or_name);
    buf = get_buffer(buffer_name);
    free(buffer_name);

    return buf ? get_or_make_buffer_object(buf) : LISP_NIL;
  } else {
    lisp_wrong_type_arg("get-buffer", 1, buffer_or_name);
    return LISP_NIL; // Won't reach here, but satisfies compiler
  }
}

static Lisp lisp_get_buffer_create(Lisp buffer_or_name) {
  Buffer *buf = NULL;

  if (LISP_IS_A_P(buffer_or_name, buffer_type)) {
    // It's already a buffer object - just return it
    return lisp_own(buffer_or_name);
  } else if (lisp_is_string(buffer_or_name)) {
    // It's a string name - get or create it
    char *buffer_name = lisp_to_locale_string(buffer_or_name);
    buf = get_buffer_create(buffer_name);
    free(buffer_name);

    return get_or_make_buffer_object(buf);
  } else {
    lisp_wrong_type_arg("get-buffer-create", 1, buffer_or_name);
    return LISP_NIL; // Won't reach here, but satisfies compiler
  }
}

static Lisp lisp_current_buffer(void) {
  if (!current_buffer)
    return LISP_NIL;
  return get_or_make_buffer_object(current_buffer);
}

static Lisp lisp_buffer_name(Lisp buf_arg) {
  Buffer *buf;

  if (LISP_UNBOUND_P(buf_arg) || lisp_is_false(buf_arg)) {
    buf = current_buffer;
  } else if (LISP_IS_A_P(buf_arg, buffer_type)) {
    buf = lisp_to_buffer(buf_arg);
  } else {
    lisp_wrong_type_arg("buffer-name", 1, buf_arg);
  }

  if (!buf)
    return LISP_NIL;
  return lisp_from_locale_string(buf->name);
}

static Lisp lisp_buffer_list(void) {
  if (!all_buffers)
    return LISP_NIL;

  Lisp list = LISP_NIL;
  Buffer *buf = all_buffers;

  do {
    Lisp buf_obj = get_or_make_buffer_object(buf);
    list = lisp_cons(buf_obj, list);
    buf = buf->next;
  } while (buf != all_buffers);

  return lisp_reverse(list);
}

static Lisp lisp_append_to_buffer(Lisp buffer_or_name, Lisp start, Lisp end) {
  Buffer *buf = NULL;
  if (lisp_is_string(buffer_or_name)) {
    char *name = lisp_to_utf8_string(buffer_or_name);
    buf = get_buffer_create(name); // creates if doesn't exist, per docstring
    free(name);
  } else if (LISP_IS_A_P(buffer_or_name, buffer_type)) {
    buf = lisp_to_buffer(buffer_or_name);
  } else {
    lisp_wrong_type_arg("append-to-buffer", 1, buffer_or_name);
    return LISP_UNSPECIFIED;
  }

  size_t s, e;
  if (LISP_UNBOUND_P(start) || LISP_UNBOUND_P(end)) {
    // Interactive: use region
    if (!current_buffer->region.active || current_buffer->region.mark < 0) {
      message("The mark is not set now, so there is no region");
      return LISP_UNSPECIFIED;
    }
    size_t pt = current_buffer->pt;
    size_t mark = (size_t)current_buffer->region.mark;
    s = pt < mark ? pt : mark;
    e = pt < mark ? mark : pt;
  } else {
    s = lisp_to_size_t(start);
    e = lisp_to_size_t(end);
  }

  append_to_buffer(buf, s, e);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_buffer_file_name(Lisp buffer_obj) {
  Buffer *buf;

  // If buffer argument is not provided, use current_buffer
  if (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj)) {
    buf = current_buffer;
  } else if (LISP_IS_A_P(buffer_obj, buffer_type)) {
    // It's a buffer foreign object
    buf = lisp_to_buffer(buffer_obj);
  } else {
    lisp_wrong_type_arg("buffer-file-name", 1, buffer_obj);
  }

  if (!buf) {
    return LISP_NIL;
  }

  char *filename = buf->filename;

  if (filename) {
    return lisp_from_locale_string(filename);
  } else {
    return LISP_NIL;
  }
}

/// Buffer local variables

static Lisp lisp_set_default(Lisp symbol, Lisp value) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("set-default", 1, symbol);
  }

  set_default(symbol, value);
  return lisp_own(value);
}

static Lisp lisp_default_value(Lisp symbol) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("default-value", 1, symbol);
  }

  return default_value(symbol);
}

static Lisp lisp_buffer_local_value(Lisp variable, Lisp buffer_obj) {
  if (!lisp_is_symbol(variable)) {
    lisp_wrong_type_arg("buffer-local-value", 1, variable);
  }

  Buffer *buf;

  // Make buffer argument optional - default to current_buffer
  if (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj)) {
    buf = current_buffer;
  } else {
    buf = lisp_to_buffer(buffer_obj);
    if (!buf) {
      lisp_wrong_type_arg("buffer-local-value", 2, buffer_obj);
    }
  }

  if (!buf) {
    // No current buffer - return #f or try default value
    return default_value(variable);
  }

  return buffer_local_value(variable, buf);
}

/* Give SYMBOL a value that all buffers without their own share. */
static void set_shared_value(Lisp symbol, Lisp value) {
  /* Symbol names are immutable, borrowed bytes, and this runs for ordinary
   * editor state on every key: no copies, no enumeration of bindings. */
  const char *name = lisp_symbol_name(symbol);
  lisp_hot_scalar_update(name, value);
  /* A variable of the live image has one cell, which compiled code and the
   * host both read.  Only the remaining ones are host bindings. */
  if (glemax_monad_image_binding_set(lisp_monad_image(), name, value)) {
    lisp_image_lookup_cache_invalidate();
    return;
  }
  lisp_hot_scalar_update(name, value);
  lisp_c_module_define(lisp_current_module(), name, value);

  if (strcmp(name, "frame-resize-pixelwise") == 0 && selected_frame)
    update_frame_resize_mode(selected_frame);

  /* Monad owns allocation; the former tuning knob is only type-checked. */
  if (strcmp(name, "gc-free-space-divisor") == 0)
    (void)lisp_to_size_t(value);
}

/* Returns VALUE, still owned by the caller. */
Lisp lisp_setq_impl(Lisp symbol, Lisp value) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("setq", 1, symbol);
  }

  prefix_arg_variable_changed(symbol, value);
  buffer_locals_enter();

  if (current_buffer && local_variable_if_set_p(symbol, current_buffer))
    return buffer_set(symbol, value, current_buffer);
  set_shared_value(symbol, value);
  return value;
}

static Lisp lisp_set(Lisp symbol, Lisp value) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("set", 1, symbol);
  return lisp_own(lisp_setq_impl(symbol, value));
}

static Lisp lisp_local_variable_p(Lisp symbol, Lisp buffer_obj) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("local-variable-p", 1, symbol);
  }

  Buffer *buf;
  if (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj)) {
    buf = current_buffer;
  } else {
    buf = lisp_to_buffer(buffer_obj);
    if (!buf) {
      lisp_wrong_type_arg("local-variable-p", 2, buffer_obj);
    }
  }

  return lisp_from_bool(local_variable_p(symbol, buf));
}

static Lisp lisp_local_variable_if_set_p(Lisp symbol, Lisp buffer_obj) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("local-variable-if-set-p", 1, symbol);
  }

  Buffer *buf;
  if (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj)) {
    buf = current_buffer;
  } else {
    buf = lisp_to_buffer(buffer_obj);
    if (!buf) {
      lisp_wrong_type_arg("local-variable-if-set-p", 2, buffer_obj);
    }
  }

  return lisp_from_bool(local_variable_if_set_p(symbol, buf));
}

static Lisp lisp_kill_local_variable(Lisp symbol) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("kill-local-variable", 1, symbol);
  }

  return kill_local_variable(symbol, current_buffer);
}

static Lisp lisp_kill_all_local_variables(void) {
  kill_all_local_variables(current_buffer);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_buffer_local_variables(Lisp buffer_obj) {
  Buffer *buf;
  if (LISP_UNBOUND_P(buffer_obj) || lisp_is_false(buffer_obj)) {
    buf = current_buffer;
  } else {
    buf = lisp_to_buffer(buffer_obj);
    if (!buf) {
      lisp_wrong_type_arg("buffer-local-variables", 1, buffer_obj);
    }
  }

  return buffer_local_variables(buf);
}

static Lisp lisp_text_scale_invalidate(void) {
  if (current_buffer)
    wrap_cache_invalidate(current_buffer);
  face_render_invalidate();
  return LISP_UNSPECIFIED;
}

static Lisp lisp_text_scale_prepare(void) {
  prepare_buffer_text_scale(current_buffer);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_text_scale_invalidate_all(void) {
  face_render_invalidate();
  if (all_buffers) {
    Buffer *buf = all_buffers;
    do {
      wrap_cache_invalidate(buf);
      buf = buf->next;
    } while (buf && buf != all_buffers);
  }
  return LISP_UNSPECIFIED;
}

static Lisp lisp_make_local_variable(Lisp symbol) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("make-local-variable", 1, symbol);
  }

  if (!current_buffer) {
    lisp_misc_error("make-local-variable", "No current buffer", LISP_NIL);
  }

  // If not already local, copy default value to make it local
  if (!local_variable_p(symbol, current_buffer)) {
    Lisp def_val = default_value(symbol);
    buffer_set(symbol, def_val, current_buffer);
  }

  return lisp_own(symbol);
}

static Lisp lisp_make_variable_buffer_local(Lisp symbol) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("make-variable-buffer-local", 1, symbol);
  }

  // Mark this variable as automatically buffer-local
  mark_automatically_buffer_local(symbol);

  return lisp_own(symbol);
}

static Lisp lisp_automatically_buffer_local_p(Lisp symbol) {
  if (!lisp_is_symbol(symbol)) {
    lisp_wrong_type_arg("automatically-buffer-local?", 1, symbol);
  }

  return lisp_from_bool(is_automatically_buffer_local(symbol));
}

/// WINDOW

// NOTE This is so (eq? (next-window) (next-window)) => #t
// Making Window objects have identity.
// That's needed because every call to make_window_object()
// creates a new Scheme foreign object, even if it wraps the same underlying C
// Window* pointer.

Lisp lisp_cached_symbol(Lisp *slot, const char *name) {
  if (!*slot) {
    *slot = lisp_from_utf8_symbol(name);
    lisp_gc_protect_object(*slot);
  }
  return *slot;
}

/* Unwrap a window foreign object, defaulting to the selected window when the
 * argument is omitted — the pattern of nearly every window-* command. */
Window *window_arg(const char *subr, int argno, Lisp obj) {
  if (LISP_UNBOUND_P(obj) || lisp_is_false(obj))
    return selected_frame->wm.selected;
  if (!lisp_is_true(window_p(obj)))
    lisp_wrong_type_arg(subr, argno, obj);
  return lisp_to_window(obj);
}

static Lisp lisp_window_live_p(Lisp obj) {
  return lisp_from_bool(window_live_object_p(obj));
}

static Lisp lisp_selected_window(void) {
  return get_or_make_window_object(selected_frame->wm.selected);
}

static Lisp lisp_minibuffer_window(void) {
  return get_or_make_window_object(selected_frame->wm.minibuffer_window);
}

static Lisp lisp_window_buffer(Lisp window_obj) {
  Window *win = window_arg("window-buffer", 1, window_obj);

  return get_or_make_buffer_object(win->buffer);
}

static Lisp lisp_window_point(Lisp window_obj) {
  Window *win = window_arg("window-point", 1, window_obj);

  return lisp_from_size_t(win->point);
}

static Lisp lisp_window_start(Lisp window_obj) {
  Window *win = window_arg("window-start", 1, window_obj);
  if (!win->buffer)
    return lisp_from_int(0);

  size_t start, end;
  window_visible_range(win, win->buffer, &start, &end);
  return lisp_from_size_t(start);
}

static Lisp lisp_window_end(Lisp window_obj, Lisp update) {
  (void)update; // The answer is always current
  Window *win = window_arg("window-end", 1, window_obj);
  if (!win->buffer)
    return lisp_from_int(0);
  size_t start, end;
  window_visible_range(win, win->buffer, &start, &end);
  return lisp_from_size_t(end);
}

static Lisp lisp_buffer_modified_p(Lisp buffer) {
  Buffer *buf = LISP_UNBOUND_P(buffer) || lisp_is_false(buffer)
                    ? current_buffer
                    : lisp_to_buffer(buffer);
  return lisp_from_bool(buf->modified);
}

static Lisp lisp_set_buffer_modified_p(Lisp flag) {
  current_buffer->modified = lisp_is_true(flag);
  return lisp_own(flag);
}

static Lisp lisp_vc_refresh_state(void) {
  update_vc_mode(current_buffer);
  return lisp_own(LISP_NIL);
}

void update_vc_mode(Buffer *buffer) {
  char *text = vc_mode_line_string(buffer->filename);
  Lisp symbol = lisp_symbol("vc-mode");
  Lisp value = text ? lisp_string(text) : lisp_own(LISP_NIL);
  Lisp assigned = buffer_set(symbol, value, buffer);
  lisp_drop(&assigned);
  lisp_drop(&value);
  lisp_drop(&symbol);
  free(text);
  force_mode_line_update();
}

static Lisp lisp_set_window_point(Lisp window_obj, Lisp pos_lisp) {
  if (!lisp_is_true(window_p(window_obj))) {
    lisp_wrong_type_arg("set-window-point", 1, window_obj);
  }
  if (!lisp_is_integer(pos_lisp)) {
    lisp_wrong_type_arg("set-window-point", 2, pos_lisp);
  }

  Window *win = lisp_to_window(window_obj);
  win->point = lisp_to_size_t(pos_lisp);

  // If this is the selected window, update buffer's point too
  if (win == selected_frame->wm.selected && win->buffer) {
    win->buffer->pt = win->point;
  }

  return LISP_UNSPECIFIED;
}

static Lisp lisp_window_list(void) {
  Window *leaves[MAX_LEAF_WINDOWS];
  int count =
      collect_leaf_windows(selected_frame->wm.root, leaves, MAX_LEAF_WINDOWS);

  Lisp result = LISP_NIL;
  for (int i = count - 1; i >= 0; i--) {
    result = lisp_cons(get_or_make_window_object(leaves[i]), result);
  }

  // Add minibuffer if active
  if (selected_frame->wm.minibuffer_active) {
    result = lisp_append(
        lisp_list_2(result, lisp_list_1(get_or_make_window_object(
                                selected_frame->wm.minibuffer_window))));
  }

  return result;
}

static Lisp lisp_next_window(Lisp window_obj, Lisp minibuf_lisp) {
  (void)minibuf_lisp;
  Window *win = window_arg("next-window", 1, window_obj);

  // TODO: handle minibuf argument (whether to include minibuffer in cycle)
  // For now, use your existing next_window() logic
  Window *next = next_window(win);
  return get_or_make_window_object(next);
}

static Lisp lisp_previous_window(Lisp window_obj, Lisp minibuf_lisp) {
  (void)minibuf_lisp;
  Window *win = window_arg("previous-window", 1, window_obj);

  Window *prev = previous_window(win);
  return get_or_make_window_object(prev);
}

static Lisp lisp_select_window(Lisp window_obj) {
  if (!lisp_is_true(window_p(window_obj))) {
    lisp_wrong_type_arg("select-window", 1, window_obj);
  }

  Window *win = lisp_to_window(window_obj);

  if (win == selected_frame->wm.selected) {
    return LISP_UNSPECIFIED;
  }

  // Save current window's point
  selected_frame->wm.selected->point = current_buffer->pt;

  // Switch selection
  selected_frame->wm.selected->is_selected = false;
  win->is_selected = true;
  selected_frame->wm.selected = win;

  // Update buffer and point
  current_buffer = win->buffer;
  current_buffer->pt = win->point;

  return LISP_UNSPECIFIED;
}

static Lisp lisp_window_pixel_width(Lisp window_obj) {
  Window *win = window_arg("window-width", 1, window_obj);

  return lisp_from_double(win->width);
}

static Lisp lisp_window_pixel_height(Lisp window_obj) {
  Window *win = window_arg("window-height", 1, window_obj);

  return lisp_from_double(win->height);
}

static Lisp lisp_minibuffer_window_p(Lisp window_obj) {
  Window *win = window_arg("window-minibuffer-p", 1, window_obj);

  return lisp_from_bool(is_minibuffer_window(win));
}

static Lisp lisp_set_window_buffer(Lisp window_obj, Lisp buffer_obj) {
  if (!lisp_is_true(window_p(window_obj))) {
    lisp_wrong_type_arg("set-window-buffer", 1, window_obj);
  }

  Buffer *buf = NULL;
  if (lisp_is_string(buffer_obj)) {
    char *name = lisp_to_utf8_string(buffer_obj);
    buf = get_buffer(name);
    free(name);
    if (!buf) {
      lisp_misc_error("set-window-buffer", "No buffer named ~S",
                      lisp_list_1(buffer_obj));
    }
  } else if (LISP_IS_A_P(buffer_obj, buffer_type)) {
    buf = lisp_to_buffer(buffer_obj);
  } else {
    lisp_wrong_type_arg("set-window-buffer", 2, buffer_obj);
  }

  Window *win = lisp_to_window(window_obj);
  window_show_buffer(win, buf);
  if (win == selected_frame->wm.selected)
    set_buffer(buf);

  return LISP_UNSPECIFIED;
}

static Lisp lisp_window_try_horizontal_split(Lisp window_obj) {
  Window *win = window_arg("window-try-horizontal-split", 1, window_obj);

  // Temporarily set selected window if different
  Window *original_selected = selected_frame->wm.selected;
  selected_frame->wm.selected = win;

  bool success = window_try_horizontal_split(win);

  Window *new_window = NULL;
  if (success) {
    new_window = selected_frame->wm.selected; // The newly selected window
  }

  // Restore original selection
  selected_frame->wm.selected = original_selected;

  if (new_window) {
    return get_or_make_window_object(new_window);
  } else {
    return LISP_NIL;
  }
}

static Lisp lisp_window_try_vertical_split(Lisp window_obj) {
  Window *win = window_arg("window-try-vertical-split", 1, window_obj);

  // Temporarily set selected window if different
  Window *original_selected = selected_frame->wm.selected;
  selected_frame->wm.selected = win;

  bool success = window_try_vertical_split(win);

  Window *new_window = NULL;
  if (success) {
    new_window = selected_frame->wm.selected; // The newly selected window
  }

  // Restore original selection
  selected_frame->wm.selected = original_selected;

  if (new_window) {
    return get_or_make_window_object(new_window);
  } else {
    return LISP_NIL;
  }
}

static Lisp lisp_split_window_sensibly(Lisp codepoint) {
  (void)codepoint;
  Window *new_window = split_window_sensibly();

  if (new_window) {
    return get_or_make_window_object(new_window);
  } else {
    return LISP_NIL; // Return #f if split failed
  }
}

static Lisp lisp_display_buffer(Lisp buffer_or_name, Lisp action, Lisp frame) {
  (void)action;
  (void)frame;
  Buffer *buffer = NULL;

  // Handle BUFFER-OR-NAME
  if (LISP_IS_A_P(buffer_or_name, buffer_type)) {
    buffer = lisp_to_buffer(buffer_or_name);
  } else if (lisp_is_string(buffer_or_name)) {
    char *buffer_name = lisp_to_locale_string(buffer_or_name);
    buffer = get_buffer(buffer_name);
    free(buffer_name);

    if (!buffer) {
      lisp_misc_error("display-buffer", "No buffer named ~S",
                      lisp_list_1(buffer_or_name));
    }
  } else {
    lisp_wrong_type_arg("display-buffer", 1, buffer_or_name);
  }

  Window *window = display_buffer(buffer);

  if (window) {
    return get_or_make_window_object(window);
  }

  return LISP_NIL;
}

static Lisp lisp_fit_window_to_buffer(Lisp window_obj) {
  Window *win;
  if (LISP_UNBOUND_P(window_obj) || lisp_is_false(window_obj)) {
    win = selected_frame->wm.selected;
  } else {
    win = lisp_to_window(window_obj);
    if (!win)
      return LISP_NIL;
  }
  fit_window_to_buffer(win);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_get_buffer_window(Lisp buffer_or_name) {
  Buffer *buffer = NULL;

  if (lisp_is_string(buffer_or_name)) {
    // It's a buffer name string
    char *name = lisp_to_locale_string(buffer_or_name);
    buffer = get_buffer(name);
    free(name);
  } else {
    // Assume it's a buffer object (smob)
    buffer = lisp_to_buffer(buffer_or_name);
  }

  if (!buffer)
    return LISP_NIL;

  Window *win = get_buffer_window(buffer);
  if (!win)
    return LISP_NIL;

  return get_or_make_window_object(win);
}

/* static Lisp lisp_goto_char(Lisp position) { */
/*     if (!lisp_is_integer(position)) { */
/*         lisp_wrong_type_arg("goto-char", 1, position); */
/*     } */

/*     size_t pos = lisp_to_size_t(position); */
/*     size_t result = goto_char(pos); */

/*     return lisp_from_size_t(result); */
/* } */

/// Keymap

static Lisp keymap_type;          // owned by Scheme — has finalizer
static Lisp keymap_type_borrowed; // NOT owned by Scheme — no finalizer
static Lisp keymap_object_cache;  // Hash table: KeyChordMap* -> Lisp

Lisp keymap_p(Lisp obj) {
  return lisp_from_bool(LISP_IS_A_P(obj, keymap_type) ||
                        LISP_IS_A_P(obj, keymap_type_borrowed));
}

static Lisp keymap_to_lisp_owned(KeyChordMap *map) {
  // For make-sparse-keymap: Scheme owns it, finalizer will free it
  if (!map)
    return LISP_NIL;
  Lisp obj = lisp_make_foreign_object_1(keymap_type, map);
  return obj;
}

Lisp keymap_to_lisp(KeyChordMap *map) {
  // For wrapping existing C keymaps (global map, buffer keymaps):
  // cached, no finalizer
  if (!map)
    return LISP_NIL;

  Lisp key = lisp_from_uintptr_t((uintptr_t)map);
  Lisp cached = lisp_hashq_ref(keymap_object_cache, key, LISP_NIL);
  if (lisp_is_true(cached)) {
    return cached;
  }

  Lisp obj = lisp_make_foreign_object_1(keymap_type_borrowed, map);
  lisp_hashq_set_x(keymap_object_cache, key, obj);
  return obj;
}

KeyChordMap *lisp_to_keymap(Lisp obj) {
  if (lisp_is_false(obj))
    return NULL;
  // Accept either type
  if (LISP_IS_A_P(obj, keymap_type)) {
    return lisp_foreign_object_ref(obj, 0);
  }
  if (LISP_IS_A_P(obj, keymap_type_borrowed)) {
    return lisp_foreign_object_ref(obj, 0);
  }
  lisp_wrong_type_arg("keymap", 1, obj);
  return NULL;
}

Lisp lisp_make_sparse_keymap(void) {
  KeyChordMap *map = make_sparse_keymap();
  return keymap_to_lisp_owned(map); // Scheme owns this one
}

Lisp lisp_use_local_map(Lisp keymap_lisp) {
  KeyChordMap *map = lisp_to_keymap(keymap_lisp);
  if (!current_buffer)
    return LISP_UNSPECIFIED;
  if (current_buffer->keymap_owner != LISP_NIL)
    lisp_gc_unprotect_object(current_buffer->keymap_owner);
  current_buffer->keymap_owner = LISP_NIL;
  if (map && !lisp_is_false(keymap_lisp)) {
    current_buffer->keymap_owner = keymap_lisp;
    lisp_gc_protect_object(current_buffer->keymap_owner);
  }
  use_local_map(map, current_buffer);
  return LISP_UNSPECIFIED;
}

static Lisp lisp_current_local_map(void) {
  KeyChordMap *map = current_local_map(current_buffer);
  return keymap_to_lisp(map); // borrowed — buffer owns it
}

static Lisp lisp_keymap_binding_command(Lisp map_lisp, Lisp notation_lisp) {
  if (!lisp_is_string(notation_lisp))
    lisp_wrong_type_arg("keymap-binding-command", 2, notation_lisp);
  KeyChordMap *map = lisp_to_keymap(map_lisp);
  if (!map)
    return LISP_NIL;
  char *notation = lisp_to_locale_string(notation_lisp);
  KeyChordBinding *binding = keychord_find_binding(map, notation);
  Lisp command =
      binding ? scheme_proc_for_monad_value(keychord_binding_command(binding))
              : LISP_NIL;
  free(notation);
  return command;
}

/* The binding NOTATION has in the keymaps now in effect, or NULL. */
KeyChordBinding *lisp_active_key_binding(const char *notation) {
  KeyChordMap *overriding = keymap_get_overriding();
  KeyChordBinding *binding =
      overriding ? keychord_find_binding(overriding, notation) : NULL;
  for (size_t i = keymap_stack_count; !binding && i > 0; --i)
    if (keymap_stack[i - 1])
      binding = keychord_find_binding(keymap_stack[i - 1], notation);
  KeyChordMap *local = current_buffer ? current_local_map(current_buffer) : NULL;
  if (!binding && local)
    binding = keychord_find_binding(local, notation);
  return binding ? binding : keychord_find_binding(&keymap, notation);
}

static Lisp lisp_active_keymap_binding_command(Lisp notation_lisp) {
  if (!lisp_is_string(notation_lisp))
    lisp_wrong_type_arg("%active-keymap-binding-command", 1, notation_lisp);
  KeyChordBinding *binding =
      lisp_active_key_binding(lisp_c_string(notation_lisp));
  return binding ? scheme_proc_for_monad_value(keychord_binding_command(binding))
                 : lisp_own(LISP_NIL);
}

static Lisp lisp_keymap_bindings(Lisp map_lisp) {
  KeyChordMap *map = lisp_to_keymap(map_lisp);
  if (!map)
    return LISP_NIL;

  Lisp result = LISP_NIL;
  for (size_t i = map->count; i > 0; i--) {
    const KeyChordBinding *binding = &map->bindings[i - 1];
    Lisp notation =
        lisp_from_locale_string(binding->notation ? binding->notation : "");
    Lisp command = binding->command_name && *binding->command_name
                       ? lisp_from_locale_symbol(binding->command_name)
                       : LISP_NIL;
    Lisp description = binding->description
                           ? lisp_from_locale_string(binding->description)
                           : LISP_NIL;
    Lisp row = lisp_cons(notation,
                         lisp_cons(command, lisp_cons(description, LISP_NIL)));
    result = lisp_cons(row, result);
  }
  return result;
}

static Lisp lisp_current_global_map(void) {
  KeyChordMap *map = current_global_map();
  return keymap_to_lisp(map); // borrowed — global map is static
}

static Lisp lisp_keymap_set_overriding(Lisp keymap_lisp) {
  KeyChordMap *map = lisp_to_keymap(keymap_lisp);
  if (!map)
    lisp_misc_error("keymap-set-overriding", "Invalid keymap", LISP_NIL);
  Lisp new_owner = lisp_own(keymap_lisp);
  keymap_set_overriding(map);
  if (LISP_NIMP(overriding_keymap_owner))
    lisp_drop(&overriding_keymap_owner);
  overriding_keymap_owner = new_owner;
  return LISP_UNSPECIFIED;
}

static Lisp lisp_keymap_clear_overriding(void) {
  keymap_clear_overriding();
  if (LISP_NIMP(overriding_keymap_owner))
    lisp_drop(&overriding_keymap_owner);
  overriding_keymap_owner = LISP_NIL;
  return LISP_UNSPECIFIED;
}

static Lisp lisp_keymap_overriding_binding_seen(void) {
  return lisp_from_bool(keymap_overriding_binding_seen());
}

static Lisp lisp_keymap_overriding_binding_command(void) {
  return scheme_proc_for_monad_value(keymap_overriding_binding_command());
}

// Keymap finalizer - called when Scheme GCs the keymap
// Finalizer ONLY runs for keymap_type (owned), never for keymap_type_borrowed
static void finalize_keymap(Lisp keymap_obj) {
  KeyChordMap *map = lisp_foreign_object_ref(keymap_obj, 0);
  if (map) {
    keymap_free(map);
    free(map);
  }
}

Lisp lisp_define_key(Lisp keymap_lisp, Lisp key_lisp, Lisp def_lisp) {
  if (!lisp_is_string(key_lisp)) {
    lisp_wrong_type_arg("define-key", 2, key_lisp);
  }
  if (def_lisp && lisp_is_symbol(def_lisp)) {
    Lisp command = keymap_definition_command(def_lisp);
    Lisp bound = lisp_define_key(keymap_lisp, key_lisp, command);
    lisp_drop(&command);
    return bound;
  }
  if (lisp_to_keymap(keymap_lisp) == &keymap)
    return lisp_keymap_global_set(key_lisp, def_lisp);
  if (!lisp_is_true(lisp_procedure_p(def_lisp))) {
    /* A partially migrated module may expose a command after its keymap
     * declaration, or a generic closure ABI may erase an unresolved
     * command to its zero value.  Keep loading the image; the binding is
     * simply absent until that command is defined. */
    return lisp_from_bool(false);
  }

  KeyChordMap *map = lisp_to_keymap(keymap_lisp);
  if (!map) {
    lisp_misc_error("define-key", "Invalid keymap", LISP_NIL);
  }

  char *notation = lisp_to_locale_string(key_lisp);
  char *description = get_scheme_proc_documentation(def_lisp);
  char *command_name = binding_name(def_lisp);
  lisp_mark_interactive_procedure(def_lisp, command_name);

  monad_value_t *monad_proc = monad_value_for_scheme_proc(def_lisp);
  LispNativeCommandAction native = NULL;
  bool result =
      command_name && lisp_native_command_action(command_name, &native)
          ? keychord_bind_native_named(map, notation, native, monad_proc,
                                       command_name, description,
                                       PRESS | REPEAT)
          : monad_proc && keychord_bind_monad_named(map, notation, monad_proc,
                                                    command_name, description,
                                                    PRESS | REPEAT);
  if (monad_proc)
    monad_value_release(monad_proc);
  free(command_name);

  free(notation);
  if (description) {
    free(description);
  }

  return lisp_from_bool(result);
}

/* Bind a contiguous range of character events to one command.  Keeping this
 * primitive in the keymap host layer avoids recursive image-time mutation of
 * keymaps (which can silently leave partially initialized maps). */
static Lisp lisp_define_character_range(Lisp keymap_lisp, Lisp first_lisp,
                                        Lisp last_lisp, Lisp command) {
  KeyChordMap *map = lisp_to_keymap(keymap_lisp);
  if (!map)
    lisp_wrong_type_arg("define-character-range", 1, keymap_lisp);
  if (!lisp_is_integer(first_lisp))
    lisp_wrong_type_arg("define-character-range", 2, first_lisp);
  if (!lisp_is_integer(last_lisp))
    lisp_wrong_type_arg("define-character-range", 3, last_lisp);
  if (!lisp_is_true(lisp_procedure_p(command)))
    lisp_wrong_type_arg("define-character-range", 4, command);
  int64_t first = lisp_to_int(first_lisp), last = lisp_to_int(last_lisp);
  if (first < 0 || last > 0x10ffff || first > last)
    lisp_out_of_range("define-character-range", first_lisp);
  for (int64_t code = first; code <= last; ++code) {
    char utf8[5] = {0};
    if (code < 0x80)
      utf8[0] = (char)code;
    else if (code < 0x800) {
      utf8[0] = (char)(0xc0 | (code >> 6));
      utf8[1] = (char)(0x80 | (code & 0x3f));
    } else if (code < 0x10000) {
      utf8[0] = (char)(0xe0 | (code >> 12));
      utf8[1] = (char)(0x80 | ((code >> 6) & 0x3f));
      utf8[2] = (char)(0x80 | (code & 0x3f));
    } else {
      utf8[0] = (char)(0xf0 | (code >> 18));
      utf8[1] = (char)(0x80 | ((code >> 12) & 0x3f));
      utf8[2] = (char)(0x80 | ((code >> 6) & 0x3f));
      utf8[3] = (char)(0x80 | (code & 0x3f));
    }
    Lisp key = lisp_from_utf8_string(utf8);
    char *notation = lisp_to_locale_string(key);
    if (code == 32) {
      free(notation);
      notation = strdup("SPC");
    }
    char *name = lisp_proc_name(command);
    char *doc = get_scheme_proc_documentation(command);
    monad_value_t *proc = monad_value_for_scheme_proc(command);
    if (!notation || !proc ||
        !keychord_bind_monad_named(map, notation, proc, name, doc,
                                   PRESS | REPEAT)) {
      free(notation);
      free(name);
      free(doc);
      if (proc)
        monad_value_release(proc);
      lisp_drop(&key);
      lisp_errorf("define-character-range",
                  "could not bind character U+%04" PRIX64, (uint64_t)code);
    }
    free(notation);
    free(name);
    free(doc);
    monad_value_release(proc);
    lisp_drop(&key);
  }
  return LISP_UNSPECIFIED;
}

#include <libgen.h>
#include <pwd.h>
#include <sys/stat.h>
#include <unistd.h>

static bool file_exists(const char *path) {
  struct stat st;
  return stat(path, &st) == 0 && S_ISREG(st.st_mode);
}

static const char *get_home_directory(void) {
  const char *home = getenv("HOME");
  if (home)
    return home;

  struct passwd *pw = getpwuid(getuid());
  if (pw)
    return pw->pw_dir;

  return NULL;
}

// Find and set user-init-file
static void setup_user_init_file(void) {
  char path[1024];
  char *init_file = NULL;
  char *glemax_dir = NULL;

  // --batch and -q share init-file suppression.  But
  // user-glemax-directory still points at the config dir, because lisp
  // libraries reference it at load time (e.g. savehist computes its history
  // file path from it).
  if ((batch_mode && !lisp_core_recording_image()) || skip_user_init_file) {
    lisp_c_define("user-init-file", LISP_NIL);
    const char *home = get_home_directory();
    if (home) {
      char cfg[1024];
      snprintf(cfg, sizeof(cfg), "%s/.config/glemax", home);
      lisp_c_define("user-glemax-directory", lisp_from_locale_string(cfg));
    } else {
      lisp_c_define("user-glemax-directory", LISP_NIL);
    }
    return;
  }

// Helper macro to set both variables and return
#define SET_AND_RETURN(init_path)                                              \
  do {                                                                         \
    init_file = strdup(init_path);                                             \
    char *tmp = strdup(init_path);                                             \
    glemax_dir = strdup(dirname(tmp));                                         \
    free(tmp);                                                                 \
    goto define_vars;                                                          \
  } while (0)

  // Try ./init.mon first (current directory)
  snprintf(path, sizeof(path), "./init.mon");
  if (file_exists(path)) {
    char abs_path[1024];
    if (realpath(path, abs_path)) {
      SET_AND_RETURN(abs_path);
    }
  }

  const char *home = get_home_directory();
  if (!home) {
    // No home → no init file, no glemax dir
    goto define_false;
  }

  // Try ~/.glemax
  snprintf(path, sizeof(path), "%s/.glemax", home);
  if (file_exists(path)) {
    SET_AND_RETURN(path);
  }

  // Try ~/.glemax.d/init.mon
  snprintf(path, sizeof(path), "%s/.glemax.d/init.mon", home);
  if (file_exists(path)) {
    SET_AND_RETURN(path);
  }

  // Try ~/.config/glemax/init.mon
  snprintf(path, sizeof(path), "%s/.config/glemax/init.mon", home);
  if (file_exists(path)) {
    SET_AND_RETURN(path);
  }

define_false:
  // No init file found
  lisp_c_define("user-init-file", LISP_NIL);
  lisp_c_define("user-glemax-directory", LISP_NIL);
  return;

define_vars:
  // Define both variables
  lisp_c_define("user-init-file", lisp_from_locale_string(init_file));
  lisp_c_define("user-glemax-directory", lisp_from_locale_string(glemax_dir));

  // Clean up
  free(init_file);
  free(glemax_dir);
}

// Add this near the top with other global variables
static Lisp load_path = NULL;

static size_t failed_loads;
size_t lisp_failed_load_count(void) { return failed_loads; }

// Helper function to search for file in load-path
static char *find_file_in_load_path(const char *filename) {
  if (!filename)
    return NULL;
  // If filename is absolute or starts with ./ or ../, use it directly
  if (filename[0] == '/' || (filename[0] == '.' && filename[1] == '/') ||
      (filename[0] == '.' && filename[1] == '.' && filename[2] == '/')) {
    if (file_exists(filename)) {
      return strdup(filename);
    }
    return NULL;
  }

  // Search in load-path
  Lisp path_list = load_path;
  while (lisp_is_pair(path_list)) {
    Lisp path_lisp = lisp_car(path_list);

    if (lisp_is_string(path_lisp)) {
      char *dir = lisp_to_locale_string(path_lisp);
      if (!dir)
        continue;

      // Construct full path
      size_t full_path_len =
          strlen(dir) + strlen(filename) + 2; // +2 for '/' and '\0'
      char *full_path = malloc(full_path_len);
      snprintf(full_path, full_path_len, "%s/%s", dir, filename);

      free(dir);

      if (file_exists(full_path)) {
        return full_path;
      }

      free(full_path);
    }

    path_list = lisp_cdr(path_list);
  }

  return NULL;
}

static Lisp lisp_find_library_in_path(Lisp filename_lisp,
                                      Lisp directories_lisp) {
  if (!lisp_is_string(filename_lisp))
    lisp_wrong_type_arg("%find-library-in-path", 1, filename_lisp);
  char *filename = lisp_to_locale_string(filename_lisp);
  if (!filename)
    return lisp_from_locale_string("#<find-library-not-found>");

  bool explicit_path =
      filename[0] == '/' || (filename[0] == '.' && filename[1] == '/') ||
      (filename[0] == '.' && filename[1] == '.' && filename[2] == '/');
  if (explicit_path || (strchr(filename, '/') && file_exists(filename))) {
    Lisp result = lisp_from_locale_string(
        file_exists(filename) ? filename : "#<find-library-not-found>");
    free(filename);
    return result;
  }

  Lisp paths = directories_lisp;
  while (lisp_is_pair(paths)) {
    Lisp directory_lisp = lisp_car(paths);
    if (lisp_is_string(directory_lisp)) {
      char *directory = lisp_to_locale_string(directory_lisp);
      if (directory) {
        size_t length = strlen(directory) + strlen(filename) + 2;
        char *candidate = malloc(length);
        if (!candidate) {
          free(directory);
          free(filename);
          return lisp_from_locale_string("#<find-library-not-found>");
        }
        snprintf(candidate, length, "%s/%s", directory, filename);
        if (file_exists(candidate)) {
          Lisp result = lisp_from_locale_string(candidate);
          free(candidate);
          free(directory);
          free(filename);
          return result;
        }
        free(candidate);
        free(directory);
      }
    }
    paths = lisp_cdr(paths);
  }

  free(filename);
  return lisp_from_locale_string("#<find-library-not-found>");
}

static Lisp lisp_load_impl(Lisp filename, bool reload) {
  if (!lisp_is_string(filename)) {
    lisp_wrong_type_arg("load", 1, filename);
  }

  char *filename_str = lisp_to_locale_string(filename);
  char *path = NULL;
  /* Command-line --load accepts a relative path exactly as supplied. */
  if (filename_str && file_exists(filename_str))
    path = strdup(filename_str);
  if (!path)
    path = find_file_in_load_path(filename_str);

  if (!path) {
    char msg[1024];
    snprintf(msg, sizeof(msg), "Cannot open load file: %s", filename_str);
    free(filename_str);
    lisp_misc_error("load", msg, LISP_NIL);
  }

  free(filename_str);

  bool loaded =
      reload ? lisp_reload_monad_file(path) : lisp_load_monad_file(path);
  if (!loaded) {
    failed_loads++;
    fprintf(stderr,
            "glemax: skipped failed Monad module %s; continuing startup\n",
            path);
    free(path);
    return lisp_own(LISP_NIL);
  }
  Lisp result = reload ? lisp_own(LISP_T) : lisp_own(LISP_NIL);
  free(path);

  return result;
}

static Lisp lisp_load(Lisp filename) { return lisp_load_impl(filename, true); }

// Helper to add a path to load-path
static void add_to_load_path(const char *path) {
  if (access(path, F_OK) == 0) { // Check if directory exists
    char *absolute_path = realpath(path, NULL);
    Lisp path_lisp =
        lisp_from_locale_string(absolute_path ? absolute_path : path);
    free(absolute_path);
    load_path = lisp_cons(path_lisp, load_path);
  }
}

static char *project_source_path(const char *path) {
  const char *root = getenv("GLEMAX_PROJECT_ROOT");
  if (!path)
    return NULL;
  if (!root || !*root)
    return strdup(path);

  while (path[0] == '.' && path[1] == '/')
    path += 2;
  size_t root_length = strlen(root);
  size_t path_length = strlen(path);
  size_t separator = root[root_length - 1] == '/' ? 0 : 1;
  if (root_length > SIZE_MAX - separator - 1 ||
      path_length > SIZE_MAX - root_length - separator - 1)
    return NULL;

  size_t size = root_length + separator + path_length + 1;
  char *joined = malloc(size);
  if (!joined)
    return NULL;
  memcpy(joined, root, root_length);
  size_t offset = root_length;
  if (separator)
    joined[offset++] = '/';
  memcpy(joined + offset, path, path_length + 1);
  return joined;
}

static void add_project_load_path(const char *path) {
  char *resolved = project_source_path(path);
  if (resolved) {
    add_to_load_path(resolved);
    free(resolved);
  }
}

// Setup load paths
static void setup_load_paths(void) {
  // Initialize load-path as empty list
  load_path = LISP_NIL;

  // Add paths in reverse priority order (last added = highest priority)

  // System installation paths
  add_to_load_path("/usr/local/share/glemax/lisp");
  add_to_load_path("/usr/local/share/glemax/etc/themes");

  // Development paths (higher priority)
  add_project_load_path("./etc/themes");
  add_project_load_path("./lisp");

  // User's home directory (highest priority)
  const char *home = getenv("HOME");
  if (home) {
    char user_lisp_path[1024];
    snprintf(user_lisp_path, sizeof(user_lisp_path), "%s/.glemax/lisp", home);
    add_to_load_path(user_lisp_path);

    snprintf(user_lisp_path, sizeof(user_lisp_path), "%s/.glemax/themes", home);
    add_to_load_path(user_lisp_path);
  }

  // Protect from garbage collection
  lisp_gc_protect_object(load_path);

  // Make it available to Scheme code
  lisp_c_define("load-path", load_path);
}

#include <dirent.h>

// Helper function to check if a string ends with a suffix
static bool str_ends_with(const char *str, const char *suffix) {
  size_t str_len = strlen(str);
  size_t suffix_len = strlen(suffix);

  if (suffix_len > str_len) {
    return false;
  }

  return strcmp(str + str_len - suffix_len, suffix) == 0;
}

static int monad_file_name_compare(const void *left, const void *right) {
  const char *const *a = left;
  const char *const *b = right;
  return strcmp(*a, *b);
}

// Load all .mon files from a directory
static void load_directory(const char *dir_path) {
  DIR *dir = opendir(dir_path);
  if (!dir) {
    return; // Directory doesn't exist or can't be opened
  }

  char **names = NULL;
  size_t count = 0;
  size_t capacity = 0;
  struct dirent *entry;
  while ((entry = readdir(dir)) != NULL) {
    // Skip . and .. and non-.mon files
    if (strcmp(entry->d_name, ".") == 0 || strcmp(entry->d_name, "..") == 0 ||
        strcmp(entry->d_name, "subr.mon") == 0 || // Skip subr.mon
        strcmp(entry->d_name, "minor-mode.mon") == 0 ||
        strcmp(entry->d_name, "timer.mon") == 0 ||
        /* savehist's compatibility prelude loads timer.mon itself; defer
         * it until the directory pass has reached timer.mon so the live
         * image does not compile the same definitions twice. */
        strcmp(entry->d_name, "savehist.mon") == 0 ||
        strcmp(entry->d_name, "derived.mon") == 0 ||
        (strstr(dir_path, "/progmodes") != NULL &&
         strcmp(entry->d_name, "prog-mode.mon") == 0) ||
        !str_ends_with(entry->d_name, ".mon")) {
      continue;
    }
    if (count == capacity) {
      size_t next = capacity ? capacity * 2 : 16;
      char **grown = realloc(names, next * sizeof(*grown));
      if (!grown)
        break;
      names = grown;
      capacity = next;
    }
    names[count++] = strdup(entry->d_name);
  }
  closedir(dir);
  qsort(names, count, sizeof(*names), monad_file_name_compare);

  for (size_t i = 0; i < count; i++) {
    // Construct full path
    size_t full_path_len = strlen(dir_path) + strlen(names[i]) + 2;
    char *full_path = malloc(full_path_len);
    if (!full_path) {
      free(names[i]);
      continue;
    }
    snprintf(full_path, full_path_len, "%s/%s", dir_path, names[i]);

    // Check if it's a regular file
    if (file_exists(full_path) && !lisp_load_monad_file(full_path)) {
      /* glemax_monad_image_load_file has already emitted the source
       * location, form, compiler/runtime diagnostic, and error face to
       * the echo area and *Messages*.  Keep this line terse so a failed
       * module is still obvious in a terminal without replacing the
       * useful diagnostic with a generic loader error. */
      fprintf(stderr, "glemax: skipped failed Monad module %s\n", full_path);
    }

    free(full_path);
    free(names[i]);
  }
  const char *directory_name = strrchr(dir_path, '/');
  directory_name = directory_name ? directory_name + 1 : dir_path;
  if (strcmp(directory_name, "lisp") == 0) {
    size_t deferred_size = strlen(dir_path) + sizeof("/savehist.mon");
    char *deferred = malloc(deferred_size);
    if (deferred) {
      snprintf(deferred, deferred_size, "%s/savehist.mon", dir_path);
      if (file_exists(deferred) && !lisp_load_monad_file(deferred))
        fprintf(stderr, "glemax: skipped failed Monad module %s\n", deferred);
      free(deferred);
    }
  }
  free(names);
}

static Lisp lisp_directory_files(Lisp dirname) {
  if (!lisp_is_string(dirname))
    lisp_wrong_type_arg("directory-files", 1, dirname);
  char *path = lisp_to_locale_string(dirname);
  DIR *dir = opendir(path);
  free(path);
  if (!dir)
    return lisp_own(LISP_NIL);
  Lisp result = lisp_own(LISP_NIL);
  struct dirent *entry;
  while ((entry = readdir(dir)) != NULL) {
    Lisp name = lisp_string(entry->d_name);
    Lisp next = lisp_cons(name, result);
    lisp_drop(&name);
    lisp_drop(&result);
    result = next;
  }
  closedir(dir);
  return result;
}

// Preload all default themes.  Idempotent; called lazily from lisp_load_theme
// the first time a theme is actually needed, so scripts and init files that
// never load a theme never pay for interpreting ~1900 lines of theme data.
Lisp lisp_load_path(void) { return load_path; }

/* ── Foreign-object lifetime registry ─────────────────────────────────────
 *
 * Monad foreign objects wrap editor allocations that are owned by the editor,
 * not by the GC.  A stale wrapper must therefore be rejected without touching
 * the freed allocation.  Keep a tiny pointer+generation registry in C; the
 * wrapper stores the same generation in its second slot.  Address reuse then
 * cannot resurrect an old wrapper.
 */
#define FOREIGN_LIFETIME_BUCKETS 257u

typedef struct ForeignLifetimeEntry {
  void *ptr;
  uint64_t generation;
  struct ForeignLifetimeEntry *next;
} ForeignLifetimeEntry;

static ForeignLifetimeEntry *foreign_lifetime_table[FOREIGN_LIFETIME_BUCKETS];
static uint64_t next_foreign_generation = 1;

static size_t foreign_lifetime_bucket(const void *ptr) {
  uintptr_t x = (uintptr_t)ptr;
  x ^= x >> 17;
  x ^= x >> 31;
  return (size_t)(x % FOREIGN_LIFETIME_BUCKETS);
}

uint64_t foreign_lifetime_register(void *ptr) {
  if (!ptr)
    return 0;
  uint64_t generation = next_foreign_generation++;
  if (generation == 0)
    generation = next_foreign_generation++;

  ForeignLifetimeEntry *entry = malloc(sizeof *entry);
  if (!entry)
    abort();
  entry->ptr = ptr;
  entry->generation = generation;
  size_t bucket = foreign_lifetime_bucket(ptr);
  entry->next = foreign_lifetime_table[bucket];
  foreign_lifetime_table[bucket] = entry;
  return generation;
}

void foreign_lifetime_unregister(void *ptr, uint64_t generation) {
  if (!ptr || !generation)
    return;
  size_t bucket = foreign_lifetime_bucket(ptr);
  ForeignLifetimeEntry **link = &foreign_lifetime_table[bucket];
  while (*link) {
    ForeignLifetimeEntry *entry = *link;
    if (entry->ptr == ptr && entry->generation == generation) {
      *link = entry->next;
      free(entry);
      return;
    }
    link = &entry->next;
  }
}

bool foreign_lifetime_is_live(const void *ptr, uint64_t generation) {
  if (!ptr || !generation)
    return false;
  size_t bucket = foreign_lifetime_bucket(ptr);
  for (ForeignLifetimeEntry *entry = foreign_lifetime_table[bucket]; entry;
       entry = entry->next) {
    if (entry->ptr == ptr && entry->generation == generation)
      return true;
  }
  return false;
}

// Preload all default major modes
static void preload_lisp(void) {
  /* subr.mon is the editor compatibility library.  It belongs in the
   * same persistent Monad image and must precede init.mon. */
  if (!lisp_monad_eval_quiet("(define load-path nil)"))
    lisp_errorf("preload", "Monad could not establish load-path");
  if (!glemax_monad_image_binding_set(lisp_monad_image(), "load-path",
                                      load_path))
    lisp_errorf("preload", "Monad could not import load-path");
  if (!lisp_monad_eval_quiet("(begin (define prefix-arg nil)"
                             " (define current-prefix-arg nil))"))
    lisp_errorf("preload", "Monad could not establish prefix-arg");
  /* The command loop's hooks exist before any library adds to them. */
  if (!lisp_monad_eval_quiet("(begin (define pre-command-hook nil)"
                             " (define post-command-hook nil)"
                             " (define post-self-insert-hook nil))"))
    lisp_errorf("preload", "Monad could not establish the command hooks");
  /* Command readers update this Lisp value before dispatch.  Define it in
   * the live image (rather than only in the compatibility symbol table) so
   * migrated interactive commands can refer to it during compilation. */
  if (!lisp_monad_eval_quiet("(define this-command False)"))
    lisp_errorf("preload", "Monad could not establish this-command");
  if (!lisp_monad_eval_quiet("(define last-command False)"))
    lisp_errorf("preload", "Monad could not establish last-command");
  if (!lisp_monad_eval_quiet("(define this-command-event False)"))
    lisp_errorf("preload", "Monad could not establish this-command-event");
  if (!lisp_monad_eval_quiet("(define default-directory \"./\")"))
    lisp_errorf("preload", "Monad could not establish default-directory");
  if (!lisp_monad_eval_quiet("(define truncate-lines False)"))
    lisp_errorf("preload", "Monad could not establish truncate-lines");
  if (!lisp_monad_eval_quiet("(define user-glemax-directory \"./\")"))
    lisp_errorf("preload", "Monad could not establish user-glemax-directory");
  if (!lisp_monad_eval_quiet("(define completion-styles '(basic))"))
    lisp_errorf("preload", "Monad could not establish completion-styles");
  if (!lisp_monad_eval_quiet("(begin (define comment-start nil)"
                             " (define comment-end \"\"))"))
    lisp_errorf("preload", "Monad could not establish comment-start");
  if (!lisp_monad_eval_quiet("(define tab-width 8)"))
    lisp_errorf("preload", "Monad could not establish tab-width");
  /* `read-file-name' is a native minibuffer primitive.  It must not be
   * replaced with the old read-from-minibuffer alias: that loses filename
   * completion and the directory-aware prompt contract. */
  if (!lisp_monad_eval_quiet("(define string-append string-concatenate)"))
    lisp_errorf("preload", "Monad could not establish string-append");
  /* Give the C equality primitive its portable HM signature in the Monad
   * image before user modules are checked. */
  if (!lisp_monad_eval_quiet("(define (eq? left right) (equal? left right))"))
    lisp_errorf("preload", "Monad could not establish eq?");
  if (!lisp_monad_eval("(define rainbow-html-colors-alist "
                       "(list (list \"black\" \"#000000\") "
                       "(list \"white\" \"#ffffff\")))"))
    lisp_errorf("preload", "Monad could not establish rainbow colors");
  /* Keep the same value visible through the dynamic image bridge while the
   * compiler's top-level list-cell ABI is being finalized. */
  Lisp black = lisp_list2(lisp_string("black"), lisp_string("#000000"));
  Lisp white = lisp_list2(lisp_string("white"), lisp_string("#ffffff"));
  Lisp colors = lisp_list2(black, white);
  lisp_c_define("rainbow-html-colors-alist", colors);
  char *subr_path = project_source_path("./lisp/subr.mon");
  if (!subr_path)
    lisp_errorf("preload", "could not resolve lisp/subr.mon path");
  if (access(subr_path, R_OK) == 0 && !lisp_load_monad_file(subr_path)) {
    free(subr_path);
    lisp_errorf("preload", "Monad could not load lisp/subr.mon");
  }
  free(subr_path);

  /* The old Scheme startup loaded the macro providers before the directory
   * pass because directory order is not stable.  Preserve that contract in
   * the single Monad image, then load every remaining migrated library so
   * their commands and keymap contributions exist before init.mon runs. */
  static const char *macro_files[] = {
      "./lisp/timer.mon",
      "./lisp/minor-mode.mon",
      "./lisp/derived.mon",
      "./lisp/progmodes/prog-mode.mon",
  };
  for (size_t i = 0; i < sizeof(macro_files) / sizeof(macro_files[0]); i++) {
    char *macro_path = project_source_path(macro_files[i]);
    if (!macro_path)
      lisp_errorf("preload", "could not resolve Monad module path");
    if (access(macro_path, R_OK) == 0)
      (void)lisp_load_monad_file(macro_path);
    free(macro_path);
  }

  char *lisp_directory = project_source_path("./lisp");
  if (!lisp_directory)
    lisp_errorf("preload", "could not resolve lisp directory path");
  load_directory(lisp_directory);
  free(lisp_directory);
  /* Reassert the image-owned table after every migrated module has been
   * compiled; this also exercises the live REPL list-cell path rather than
   * relying on a stale module global. */
  (void)lisp_monad_eval_quiet("(set! rainbow-html-colors-alist "
                              "(list (list \"black\" \"#000000\") "
                              "(list \"white\" \"#ffffff\")))");
}

// Preload all default major modes
static void preload_progmodes(void) {
  char *progmodes_directory = project_source_path("./lisp/progmodes");
  if (!progmodes_directory)
    lisp_errorf("preload", "could not resolve lisp/progmodes path");
  load_directory(progmodes_directory);
  free(progmodes_directory);
}

// Scheme wrapper for load-directory
static Lisp lisp_load_directory(Lisp dirname) __attribute__((unused));
static Lisp lisp_load_directory(Lisp dirname) {
  if (!lisp_is_string(dirname)) {
    lisp_wrong_type_arg("load-directory", 1, dirname);
  }

  char *dir_path = lisp_to_locale_string(dirname);

  if (access(dir_path, F_OK) != 0) {
    char msg[1024];
    snprintf(msg, sizeof(msg), "Directory not found: %s", dir_path);
    free(dir_path);
    lisp_misc_error("load-directory", msg, LISP_NIL);
  }

  load_directory(dir_path);
  free(dir_path);

  return LISP_UNSPECIFIED;
}

// Register C-backed interactive procedures with an explicit Monad ABI.
//
// The old helper always declared callbacks as `(0 required, 1 optional)` even
// when the C function took zero, two, or three Lisp arguments.  Monad stores
// these behind the generic lisp_t_subr type, so the mismatch can survive the C
// compiler and become undefined behaviour at invocation time.  Keep the
// common optional-prefix shape concise, but make exceptional arities explicit
// and type-check every registration at compile time.
#define ASSERT_SUBR0(fn)                                                       \
  _Static_assert(_Generic(&(fn), Lisp (*)(void): 1, default: 0),               \
                 #fn " must have signature Lisp (void)")
#define ASSERT_SUBR1(fn)                                                       \
  _Static_assert(_Generic(&(fn), Lisp (*)(Lisp): 1, default: 0),               \
                 #fn " must have signature Lisp (Lisp)")
#define ASSERT_SUBR2(fn)                                                       \
  _Static_assert(_Generic(&(fn), Lisp (*)(Lisp, Lisp): 1, default: 0),         \
                 #fn " must have signature Lisp (Lisp, Lisp)")
#define ASSERT_SUBR3(fn)                                                       \
  _Static_assert(_Generic(&(fn), Lisp (*)(Lisp, Lisp, Lisp): 1, default: 0),   \
                 #fn " must have signature Lisp (Lisp, Lisp, Lisp)")

#define REGISTER_COMMAND_BODY(scheme_name, lisp_func, req, opt, rst, spec)     \
  do {                                                                         \
    lisp_c_define_gsubr(scheme_name, req, opt, rst, lisp_func);                \
    finish_command(scheme_name, spec, lisp_func##_doc);                        \
  } while (0)

/* Most editor commands take one optional numeric argument. */
#define REGISTER_COMMAND(scheme_name, lisp_func, spec)                         \
  do {                                                                         \
    ASSERT_SUBR1(lisp_func);                                                   \
    REGISTER_COMMAND_BODY(scheme_name, lisp_func, 0, 1, 0, spec);              \
  } while (0)

/* Native editor commands have two intentionally separate entry points:
 * lisp_func is the full Monad/object-space ABI used by Lisp calls and M-x;
 * lisp_func##_native is the zero-allocation keypress ABI.  The latter is
 * safe because the command loop has already established prefix state before
 * the keymap invokes it. */
#define REGISTER_NATIVE_COMMAND(scheme_name, lisp_func, spec)                  \
  do {                                                                         \
    ASSERT_SUBR1(lisp_func);                                                   \
    REGISTER_COMMAND_BODY(scheme_name, lisp_func, 0, 1, 0, spec);              \
    lisp_register_native_command((scheme_name), lisp_func##_native);           \
  } while (0)

#define REGISTER_COMMAND0(scheme_name, lisp_func, spec)                        \
  do {                                                                         \
    ASSERT_SUBR0(lisp_func);                                                   \
    REGISTER_COMMAND_BODY(scheme_name, lisp_func, 0, 0, 0, spec);              \
  } while (0)

#define REGISTER_COMMAND1(scheme_name, lisp_func, spec)                        \
  do {                                                                         \
    ASSERT_SUBR1(lisp_func);                                                   \
    REGISTER_COMMAND_BODY(scheme_name, lisp_func, 1, 0, 0, spec);              \
  } while (0)

#define REGISTER_COMMAND2(scheme_name, lisp_func, spec)                        \
  do {                                                                         \
    ASSERT_SUBR2(lisp_func);                                                   \
    REGISTER_COMMAND_BODY(scheme_name, lisp_func, 2, 0, 0, spec);              \
  } while (0)

/* One required argument followed by two optional arguments. */
#define REGISTER_COMMAND_1_2(scheme_name, lisp_func, spec)                     \
  do {                                                                         \
    ASSERT_SUBR3(lisp_func);                                                   \
    REGISTER_COMMAND_BODY(scheme_name, lisp_func, 1, 2, 0, spec);              \
  } while (0)

Lisp lisp_set_buffer(Lisp buffer_or_name) {
  Buffer *buf = NULL;

  if (LISP_IS_A_P(buffer_or_name, buffer_type)) {
    buf = lisp_to_buffer(buffer_or_name);
  } else if (lisp_is_string(buffer_or_name)) {
    char *name = lisp_to_locale_string(buffer_or_name);
    buf = get_buffer(name);
    free(name);

    if (!buf) {
      lisp_misc_error("set-buffer", "No buffer named ~S",
                      lisp_list_1(buffer_or_name));
    }
  } else {
    lisp_wrong_type_arg("set-buffer", 1, buffer_or_name);
  }

  if (!buf) {
    return LISP_NIL;
  }

  // Just change current_buffer (don't update windows), but keep the
  // active keymaps in sync with the newly selected buffer.
  set_buffer(buf);

  return get_or_make_buffer_object(buf);
}

static const char *lisp_property_key(Lisp property) {
  if (lisp_is_symbol(property))
    return lisp_symbol_name(property);
  if (lisp_is_string(property))
    return lisp_c_string(property);
  lisp_wrong_type_arg("property", 2, property);
  return "";
}

static Lisp lisp_object_property_primitive(Lisp object, Lisp property) {
  return lisp_object_property(object, property);
}

static Lisp lisp_set_object_property_primitive(Lisp object, Lisp property,
                                               Lisp value) {
  lisp_set_property(object, lisp_property_key(property), value);
  return LISP_NIL;
}

static Lisp lisp_set_procedure_property_primitive(Lisp procedure, Lisp property,
                                                  Lisp value) {
  lisp_set_procedure_property_x(procedure, property, value);
  if (lisp_is_symbol(property) &&
      strcmp(lisp_symbol_name(property), "interactive-spec") == 0) {
    char *name = lisp_proc_name(procedure);
    lisp_mark_interactive_procedure(procedure, name);
    free(name);
  }
  return LISP_NIL;
}

static Lisp lisp_error_primitive(Lisp args) {
  Lisp data = LISP_NIL;
  if (lisp_is_cons(args)) {
    Lisp text = format_message("error", lisp_car_borrowed(args),
                               lisp_cdr_borrowed(args));
    data = lisp_cons(text, LISP_NIL);
    lisp_drop(&text);
  }
  lisp_throw("misc-error", data);
  return LISP_NIL;
}

static Lisp lisp_user_error(Lisp format, Lisp args) {
  Lisp text = format_message("user-error", format, args);
  Lisp data = lisp_cons(text, LISP_NIL);
  lisp_drop(&text);
  char *message = lisp_to_locale_string(lisp_car_borrowed(data));
  lisp_throw_with_message("user-error", data, message);
  return LISP_NIL;
}

static void *gc_after_hook(void *hook_data, void *fn_data, void *data) {
  (void)data;
  Lisp gcs_done_var = (Lisp)fn_data;
  Lisp gc_times =
      lisp_cdr(lisp_assq(lisp_from_utf8_symbol("gc-times"), lisp_gc_stats()));
  lisp_variable_set_x(gcs_done_var, gc_times);
  return hook_data;
}

static Lisp lisp_garbage_collect(void) {
  lisp_gc();
  return lisp_gc_stats();
}

#include "theme.h"
static void register_native_commands(void);

void lisp_init_bindings(void) {

  /* Establish the idle epoch before timer.mon creates its first timers. */
  lisp_note_activity();

  lisp_c_define("gcs-done", lisp_from_size_t(0));
  Lisp gcs_done_var = lisp_c_lookup("gcs-done");
  (void)gcs_done_var;

  setup_load_paths();

  /* The native image no longer loads the legacy init file, so establish the
   * editor's baseline modeline explicitly.  A missing format is interpreted by
   * the renderer as an empty modeline even though the mode-line faces exist. */
  lisp_c_define("mode-line-format",
                lisp_from_locale_string(" U:%1*%1+-  %12b   %p L%l  (%m)"));

  // Foreign object types for the C objects exposed to Scheme; the macro
  // in lisp.h generates type + identity cache + wrap/unwrap/predicate.
  init_buffer_type("buffer");
  init_window_type("window");
  init_marker_bindings();

  Lisp name, slots;
  // Owned keymap type (Scheme called make-sparse-keymap, finalizer frees it)
  name = lisp_from_utf8_symbol("keymap");
  slots = lisp_list_1(lisp_from_utf8_symbol("data"));
  keymap_type = lisp_make_foreign_object_type(name, slots, finalize_keymap);

  // Borrowed keymap type (wraps C-owned keymaps, no finalizer)
  name = lisp_from_utf8_symbol("keymap-borrowed");
  slots = lisp_list_1(lisp_from_utf8_symbol("data"));
  keymap_type_borrowed = lisp_make_foreign_object_type(name, slots, NULL);

  // Cache for borrowed keymaps
  keymap_object_cache = lisp_make_hash_table(lisp_from_int(16));
  lisp_gc_protect_object(keymap_object_cache);

  setup_user_init_file();

  init_glemax_bindings();
  init_undo_bindings();
  init_fileio_bindings();
  init_face_bindings();
  init_textprop_bindings();
  init_isearch_bindings();
  profiler_native_init();
  lisp_c_define_gsubr("mode-line-format-visible-p", 0, 0, 0,
                      lisp_mode_line_format_visible_p);
  lisp_c_define_gsubr("substring", 2, 1, 0, lisp_monad_substring);
  lisp_c_define_gsubr("string-rindex", 2, 0, 0, lisp_monad_string_rindex);
  lisp_c_define_gsubr("string-index", 2, 0, 0, lisp_monad_string_index);
  lisp_c_define_gsubr("string-ref", 2, 0, 0, lisp_monad_string_ref);
  lisp_c_define_gsubr("string->symbol", 1, 0, 0, lisp_monad_string_to_symbol);
  lisp_c_define_gsubr("symbol->string", 1, 0, 0, lisp_monad_symbol_to_string);
  lisp_c_define_gsubr("string=?", 2, 0, 0, lisp_monad_string_equal);
  lisp_c_define_gsubr("string-contains?", 2, 0, 0, lisp_monad_string_contains);
  /* Historical editor code uses both spellings.  Keep the compatibility
   * name in the host surface so loading init.mon cannot redefine a binding
   * that the compiler has already specialized. */
  lisp_c_define_gsubr("string-contains", 2, 0, 0, lisp_monad_string_contains);
  lisp_c_define_gsubr("string-position", 2, 0, 0, lisp_monad_string_position);
  lisp_c_define_gsubr("string-prefix?", 2, 0, 0, lisp_monad_string_prefix);
  lisp_c_define_gsubr("string-suffix?", 2, 0, 0, lisp_monad_string_suffix);
  lisp_c_define_gsubr("string-split", 2, 0, 0, lisp_monad_string_split);
  lisp_c_define_gsubr("string-trim-right", 1, 1, 0,
                      lisp_monad_string_trim_right);
  lisp_c_define_gsubr("string-ci=?", 2, 0, 0, lisp_monad_string_ci_equal);
  lisp_c_define_gsubr("string-prefix-ci?", 2, 0, 0,
                      lisp_monad_string_prefix_ci);
  lisp_c_define_gsubr("string<?", 2, 0, 0, lisp_monad_string_less);
  lisp_c_define_gsubr("char-ci=?", 2, 0, 0, lisp_monad_char_ci_equal);
  lisp_c_define_gsubr("char=?", 2, 0, 0, lisp_monad_char_equal);
  lisp_c_define_gsubr("char<?", 2, 0, 0, lisp_monad_char_less);
  lisp_c_define_gsubr("open-input-string", 1, 0, 0,
                      lisp_monad_open_input_string);
  lisp_c_define_gsubr("open-input-file", 1, 0, 0, lisp_monad_open_input_file);
  lisp_c_define_gsubr("open-input-pipe", 1, 0, 0, lisp_monad_open_input_pipe);
  lisp_c_define_gsubr("input-port?", 1, 0, 0, lisp_monad_input_port_p);
  lisp_c_define_gsubr("current-input-port", 0, 0, 0,
                      lisp_monad_current_input_port);
  lisp_c_define_gsubr("eof-object?", 1, 0, 0, lisp_monad_is_eof);
  lisp_c_define_gsubr("read-char", 0, 1, 0, lisp_monad_read_char);
  lisp_c_define_gsubr("read", 0, 1, 0, lisp_monad_read);
  lisp_c_define_gsubr("read-line", 0, 1, 0, lisp_monad_read_line);
  lisp_c_define_gsubr("close-input-port", 1, 0, 0, lisp_monad_close_input_port);
  lisp_c_define_gsubr("close-pipe", 1, 0, 0, lisp_monad_close_input_port);
  lisp_c_define_gsubr("string-downcase", 1, 0, 0, lisp_monad_string_downcase);
  lisp_c_define_gsubr("string-upcase", 1, 0, 0, lisp_monad_string_upcase);
  lisp_c_define_gsubr("Boolean?", 1, 0, 0, lisp_monad_boolean_p);
  lisp_c_define_gsubr("number?", 1, 0, 0, lisp_monad_number_p);
  lisp_c_define_gsubr("float?", 1, 0, 0, lisp_monad_float_p);
  lisp_c_define_gsubr("String?", 1, 0, 0, lisp_monad_string_p);
  lisp_c_define_gsubr("Char?", 1, 0, 0, lisp_monad_char_p);
  lisp_c_define_gsubr("symbol?", 1, 0, 0, lisp_monad_symbol_p);
  lisp_c_define_gsubr("pair?", 1, 0, 0, lisp_monad_pair_p);
  lisp_c_define_gsubr("nil?", 1, 0, 0, lisp_monad_nil_p);
  lisp_c_define_gsubr("procedure?", 1, 0, 0, lisp_monad_procedure_p);
  lisp_c_define_gsubr("provide", 1, 0, 0, lisp_monad_provide);
  lisp_c_define_gsubr("%feature-source-file", 1, 0, 0,
                      lisp_monad_feature_source_file);
  lisp_c_define_gsubr("%loaded-module-source", 1, 0, 0,
                      lisp_monad_loaded_module_source);
  lisp_c_define_gsubr("current-module", 0, 0, 0, lisp_monad_current_module);
  lisp_c_define_gsubr("module-ref", 2, 0, 0, lisp_monad_module_ref);
  lisp_c_define_gsubr("module-variable", 2, 0, 0, lisp_monad_module_variable);
  lisp_c_define_gsubr("variable-ref", 1, 0, 0, lisp_monad_variable_ref);
  lisp_c_define_gsubr("variable-bound?", 1, 0, 0, lisp_monad_variable_bound_p);
  lisp_c_define_gsubr("defalias", 2, 0, 0, lisp_monad_defalias);
  lisp_c_define_gsubr("funcall", 1, 0, 1, lisp_monad_funcall);
  lisp_c_define_gsubr("fboundp", 1, 0, 0, lisp_fboundp);
  lisp_c_define_gsubr("symbol-function", 1, 0, 0, lisp_symbol_function);
  lisp_c_define_gsubr("apply-spread", 1, 0, 1, lisp_monad_apply);
  lisp_c_define_gsubr("apply", 1, 0, 1, lisp_monad_apply);
  {
    Lisp documentation_key = lisp_from_utf8_symbol("documentation");
    Lisp defalias_proc = lisp_variable_ref(lisp_c_lookup("defalias"));
    Lisp defalias_doc = lisp_from_utf8_string(
        "Bind ALIAS to FUNCTION.  FUNCTION may be a procedure or a symbol "
        "naming a bound procedure.  Named targets retain a `definition-name' "
        "link for source navigation.");
    Lisp funcall_proc = lisp_variable_ref(lisp_c_lookup("funcall"));
    Lisp funcall_doc = lisp_from_utf8_string(
        "Call FUNCTION with ARGUMENTS and return its result.");
    lisp_set_procedure_property_x(defalias_proc, documentation_key,
                                  defalias_doc);
    lisp_set_procedure_property_x(funcall_proc, documentation_key, funcall_doc);
    lisp_drop(&documentation_key);
    lisp_drop(&defalias_proc);
    lisp_drop(&defalias_doc);
    lisp_drop(&funcall_proc);
    lisp_drop(&funcall_doc);
  }
  lisp_c_define_gsubr("module-define!", 3, 0, 0, lisp_monad_module_define);
  lisp_c_define_gsubr("defined?", 1, 0, 0, lisp_monad_defined_p);
  lisp_c_define_gsubr("string-concatenate", 0, 0, 1,
                      lisp_monad_string_concatenate);
  /* Monad's variadic rest ABI already supplies the complete argument list
   * to a zero-required primitive.  Keeping append on that same ABI avoids
   * the legacy required-prefix adapter dropping later strings. */
  lisp_c_define_gsubr("string-append", 0, 0, 1, lisp_monad_string_concatenate);
  lisp_c_define_gsubr("string-join", 2, 0, 0, lisp_monad_string_join);
  lisp_c_define_gsubr("string->list", 1, 0, 0, lisp_monad_string_to_list);
  lisp_c_define_gsubr("list->string", 1, 0, 0, lisp_monad_list_to_string);
  lisp_c_define_gsubr("string-length", 1, 0, 0, lisp_monad_string_length);
  lisp_c_define_gsubr("monotonic-time", 0, 0, 0, lisp_monad_monotonic_time);
  lisp_c_define_gsubr("timer-note-activity-native", 0, 0, 0,
                      lisp_timer_note_activity_native);
  lisp_c_define_gsubr("timer-last-activity-time", 0, 0, 0,
                      lisp_timer_last_activity_time);
  lisp_c_define_gsubr("string->number", 1, 0, 0, lisp_monad_string_to_number);
  lisp_c_define_gsubr("number-to-string", 1, 0, 0, lisp_monad_number_to_string);
  lisp_c_define_gsubr("String", 1, 0, 0, lisp_monad_char_to_string);
  lisp_c_define_gsubr("list-length", 1, 0, 0, lisp_monad_list_length);
  lisp_c_define_gsubr("list-ref", 2, 0, 0, lisp_monad_list_ref);
  lisp_c_define_gsubr("eq?", 2, 0, 0, lisp_monad_eq);
  define_builtin_functions();
  lisp_c_define_gsubr("number->string", 1, 0, 0, lisp_monad_number_to_string);
  lisp_c_define_gsubr("test-escape-text", 1, 0, 0, lisp_monad_test_escape_text);
  lisp_c_define_gsubr("test-normalize", 1, 0, 0, lisp_monad_test_normalize);
  lisp_c_define_gsubr("quotient", 2, 0, 0, lisp_monad_test_quotient);
  lisp_c_define_gsubr("remainder", 2, 0, 0, lisp_monad_test_remainder);
  lisp_c_define_gsubr("display", 1, 1, 0, lisp_monad_display);
  lisp_c_define_gsubr("write", 1, 1, 0, lisp_monad_write);
  lisp_c_define_gsubr("force-output", 0, 1, 0, lisp_monad_force_output);
  lisp_c_define_gsubr("open-output-string", 0, 0, 0, lisp_open_output_string);
  lisp_c_define_gsubr("get-output-string", 1, 0, 0, lisp_get_output_string);
  lisp_c_define_gsubr("open-output-file", 1, 0, 0, lisp_monad_open_output_file);
  lisp_c_define_gsubr("output-port?", 1, 0, 0, lisp_monad_output_port_p);
  lisp_c_define_gsubr("port-closed?", 1, 0, 0, lisp_monad_port_closed_p);
  lisp_c_define_gsubr("current-output-port", 0, 0, 0,
                      lisp_monad_current_output_port);
  lisp_c_define_gsubr("close-output-port", 1, 0, 0,
                      lisp_monad_close_output_port);
  lisp_c_define_gsubr("format", 1, 0, 1, lisp_monad_format);
  lisp_c_define_gsubr("format-message", 1, 0, 1, lisp_format_message);
  lisp_c_define_gsubr("with-output-to-file", 2, 0, 0,
                      lisp_monad_with_output_to_file);
  lisp_c_define_gsubr("dirname", 1, 0, 0, lisp_monad_dirname);
  lisp_c_define_gsubr("mkdir", 1, 0, 0, lisp_monad_mkdir);
  lisp_c_define_gsubr("primitive-load", 1, 0, 0, lisp_c_primitive_load);
  lisp_c_define_gsubr("call-with-output-string", 1, 0, 0,
                      lisp_monad_call_with_output_string);
  lisp_c_define_gsubr("make-hash-table", 0, 1, 0, lisp_monad_make_hash_table);
  lisp_c_define_gsubr("hash-ref", 2, 1, 0, lisp_monad_hash_ref);
  lisp_c_define_gsubr("hash-set!", 3, 0, 0, lisp_monad_hash_set);
  lisp_c_define_gsubr("hash-map->list", 2, 0, 0, lisp_monad_hash_map_to_list);
  lisp_c_define_gsubr("memq", 2, 0, 0, lisp_monad_memq);
  lisp_c_define_gsubr("member", 2, 0, 0, lisp_monad_member);
  lisp_c_define_gsubr("memv", 2, 0, 0, lisp_monad_memv);
  lisp_c_define_gsubr("for-each", 2, 0, 0, lisp_monad_for_each);
  lisp_c_define_gsubr("assq", 2, 0, 0, lisp_monad_assq);
  lisp_c_define_gsubr("assq-ref", 2, 0, 0, lisp_monad_assq_ref);
  lisp_c_define_gsubr("acons", 3, 0, 0, lisp_monad_acons);
  lisp_c_define_gsubr("catch", 3, 0, 0, lisp_monad_catch);
  lisp_c_define_gsubr("error", 0, 0, 1, lisp_error_primitive);
  lisp_c_define_gsubr("user-error", 1, 0, 1, lisp_user_error);
  /* The editor's hook API is called with a hook symbol.  A fixed first
   * argument keeps that symbol intact across Monad's typed foreign-call
   * boundary; the previous variadic declaration turned the atom into an
   * empty rest list before the compatibility callback saw it. */
  lisp_c_define_gsubr("run-hooks", 1, 0, 0, lisp_run_hooks);
  lisp_c_define_gsubr("add-hook", 2, 0, 0, lisp_add_hook);
  lisp_c_define_gsubr("remove-hook", 2, 0, 0, lisp_remove_hook);
  init_condition_bindings();
  init_fns();
  init_keymaps();
  init_search_bindings();
  init_editing_bindings();
  init_paren_bindings();
  init_theme_bindings();
  init_wm_bindings();
  init_frame_bindings();

  init_buffer_locals();

  init_treesit_bindings();
  init_minibuf_bindings();

  lisp_c_define_gsubr("object-property", 2, 0, 0,
                      lisp_object_property_primitive);
  lisp_c_define_gsubr("set-object-property!", 3, 0, 0,
                      lisp_set_object_property_primitive);
  lisp_c_define_gsubr("set-procedure-property!", 3, 0, 0,
                      lisp_set_procedure_property_primitive);

  char *lisp_garbage_collect_doc =
      "Reclaim storage for Lisp objects no longer needed."
      "\n"
      "Garbage collection happens automatically if you cons more than"
      "`gc-cons-threshold' bytes of Lisp data since previous garbage "
      "collection."
      "garbage-collect normally returns a list with info on amount of space in "
      "use,"
      "where each entry has the form (NAME SIZE USED FREE), where:"
      "- NAME is a symbol describing the kind of objects this entry represents,"
      "- SIZE is the number of bytes used by each one,"
      "- USED is the number of those objects that were found live in the heap,"
      "- FREE is the number of those objects that are not live but that Emacs"
      "  keeps around for future allocations (maybe because it does not know "
      "how"
      "  to return them to the OS)."
      "\n"
      "Note that calling this function does not guarantee that absolutely all"
      "unreachable objects will be garbage-collected.  Emacs uses a"
      "mark-and-sweep garbage collector, but is conservative when it comes to"
      "collecting objects in some circumstances."
      "\n"
      "For further details, see Info node (elisp)Garbage Collection.";
  REGISTER_COMMAND0("garbage-collect", lisp_garbage_collect, "");

  lisp_c_define_gsubr("set-buffer", 1, 0, 0, lisp_set_buffer);

  char *lisp_goto_char_doc =
      "Set point to POSITION, a number or marker."
      "\n"
      "Beginning of buffer is position (point-min), end is (point-max)."
      "\n"
      "The return value is POSITION."
      "\n"
      "If called interactively, a numeric prefix argument specifies"
      "POSITION; without a numeric prefix argument, read POSITION from the"
      "minibuffer.  The default value is the number at point (if any).";
  REGISTER_COMMAND("goto-char", lisp_goto_char, "");

  lisp_c_define_gsubr("window--try-horizontal-split", 0, 1, 0,
                      lisp_window_try_horizontal_split);
  lisp_c_define_gsubr("window--try-vertical-split", 0, 1, 0,
                      lisp_window_try_vertical_split);
  lisp_c_define_gsubr("split-window-sensibly", 0, 0, 0,
                      lisp_split_window_sensibly);
  lisp_c_define_gsubr("display-buffer", 1, 2, 0, lisp_display_buffer);

  lisp_c_define_gsubr("show-cursor", 0, 0, 0, lisp_show_cursor); // Why ?
  lisp_c_define_gsubr("hide-cursor", 0, 0, 0, lisp_hide_cursor); // Why ?

  // Keymap functions
  lisp_c_define_gsubr("make-sparse-keymap", 0, 0, 0, lisp_make_sparse_keymap);
  lisp_c_define_gsubr("use-local-map", 1, 0, 0, lisp_use_local_map);
  lisp_c_define_gsubr("current-local-map", 0, 0, 0, lisp_current_local_map);
  lisp_c_define_gsubr("keymap-binding-command", 2, 0, 0,
                      lisp_keymap_binding_command);
  lisp_c_define_gsubr("%active-keymap-binding-command", 1, 0, 0,
                      lisp_active_keymap_binding_command);
  lisp_c_define_gsubr("%keymap-bindings", 1, 0, 0, lisp_keymap_bindings);
  lisp_c_define_gsubr("current-global-map", 0, 0, 0, lisp_current_global_map);
  lisp_c_define_gsubr("keymap-set-overriding", 1, 0, 0,
                      lisp_keymap_set_overriding);
  lisp_c_define_gsubr("keymap-clear-overriding", 0, 0, 0,
                      lisp_keymap_clear_overriding);
  lisp_c_define_gsubr("keymap-overriding-binding-seen?", 0, 0, 0,
                      lisp_keymap_overriding_binding_seen);
  lisp_c_define_gsubr("keymap-overriding-binding-command", 0, 0, 0,
                      lisp_keymap_overriding_binding_command);
  lisp_c_define_gsubr("define-key", 3, 0, 0, lisp_define_key);
  lisp_c_define_gsubr("define-character-range", 4, 0, 0,
                      lisp_define_character_range);

  // Buffer local variables
  lisp_c_define_gsubr("set-default!", 2, 0, 0, lisp_set_default);
  lisp_c_define_gsubr("setq-default", 2, 0, 0, lisp_set_default);
  lisp_c_define_gsubr("default-value", 1, 0, 0, lisp_default_value);
  lisp_c_define_gsubr("buffer-local-value", 1, 1, 0, lisp_buffer_local_value);
  lisp_c_define_gsubr("text-scale-invalidate", 0, 0, 0,
                      lisp_text_scale_invalidate);
  lisp_c_define_gsubr("text-scale-invalidate-all", 0, 0, 0,
                      lisp_text_scale_invalidate_all);
  lisp_c_define_gsubr("text-scale-prepare", 0, 0, 0, lisp_text_scale_prepare);

  lisp_c_define_gsubr("set", 2, 0, 0, lisp_set);
  lisp_c_define_gsubr("builtin-set", 2, 0, 0, lisp_set);
  lisp_c_define_gsubr("setq-impl", 2, 0, 0, lisp_setq_primitive);

  lisp_c_define_gsubr("local-variable?", 1, 1, 0, lisp_local_variable_p);
  lisp_c_define_gsubr("local-variable-if-set?", 1, 1, 0,
                      lisp_local_variable_if_set_p);
  lisp_c_define_gsubr("local-variable-p", 1, 1, 0, lisp_local_variable_p);
  lisp_c_define_gsubr("local-variable-if-set-p", 1, 1, 0,
                      lisp_local_variable_if_set_p);
  lisp_c_define_gsubr("kill-local-variable", 1, 0, 0, lisp_kill_local_variable);
  lisp_c_define_gsubr("kill-all-local-variables", 0, 0, 0,
                      lisp_kill_all_local_variables);
  lisp_c_define_gsubr("buffer-local-variables", 0, 1, 0,
                      lisp_buffer_local_variables);
  lisp_c_define_gsubr("make-local-variable", 1, 0, 0, lisp_make_local_variable);
  lisp_c_define_gsubr("set-default", 2, 0, 0, lisp_set_default);
  lisp_c_define_gsubr("make-variable-buffer-local", 1, 0, 0,
                      lisp_make_variable_buffer_local);
  lisp_c_define_gsubr("automatically-buffer-local?", 1, 0, 0,
                      lisp_automatically_buffer_local_p);

  // Set up common buffer-local defaults
  set_default(lisp_from_utf8_symbol("fill-column"), lisp_from_int(70));
  set_default(lisp_from_utf8_symbol("tab-width"), lisp_from_int(8));
  set_default(lisp_from_utf8_symbol("truncate-lines"), LISP_NIL);
  set_default(lisp_from_utf8_symbol("mode-line-format"),
              lisp_from_locale_string(" U:%1*%1+-  %12b   %p L%l  (%m)"));

  mark_automatically_buffer_local(lisp_from_utf8_symbol("fill-column"));
  set_default(lisp_from_utf8_symbol("comment-start"), LISP_NIL);
  set_default(lisp_from_utf8_symbol("comment-end"), lisp_string(""));
  mark_automatically_buffer_local(lisp_from_utf8_symbol("comment-start"));
  mark_automatically_buffer_local(lisp_from_utf8_symbol("comment-end"));

  lisp_c_define_gsubr("load", 1, 0, 0, lisp_load);
  lisp_c_define_gsubr("directory-files", 1, 0, 0, lisp_directory_files);

  // Eval
  char *lisp_eval_last_sexp_doc =
      "Evaluate sexp before point; print value in the echo area."
      "Interactively, EVAL-LAST-SEXP-ARG-INTERNAL is the prefix argument."
      "With a non `-' prefix argument, print output into current buffer."
      "\n"
      "Normally, this function truncates long output according to the"
      "value of the variables `eval-expression-print-length' and"
      "`eval-expression-print-level'.  With a prefix argument of zero,"
      "however, there is no such truncation."
      "Integer values are printed in several formats (decimal, octal,"
      "and hexadecimal).  When the prefix argument is -1 or the value"
      "doesn't exceed `eval-expression-print-maximum-character', an"
      "integer value is also printed as a character of that codepoint."
      "\n"
      "If `eval-expression-debug-on-error' is non-nil, which is the default,"
      "this command arranges for all errors to enter the debugger.";
  REGISTER_COMMAND("eval-last-sexp", lisp_eval_last_sexp, "p");
  REGISTER_COMMAND("eval-print-last-sexp", lisp_eval_print_last_sexp, "P");

  char *lisp_eval_buffer_doc =
      "Execute the accessible portion of current buffer as Lisp code."
      "You can use \\[narrow-to-region] to limit the part of buffer to be "
      "evaluated."
      "When called from a Lisp program (i.e., not interactively), this"
      "function accepts up to five optional arguments:"
      "BUFFER is the buffer to evaluate (nil means use current buffer),"
      " or a name of a buffer (a string)."
      "PRINTFLAG controls printing of output by any output functions in the"
      " evaluated code, such as `print', `princ', and `prin1':"
      "  a value of nil means discard it; anything else is the stream to print "
      "to."
      "  See Info node `(elisp)Output Streams' for details on streams."
      "FILENAME specifies the file name to use for `load-history'."
      "UNIBYTE is obsolete and ignored."
      "DO-ALLOW-PRINT, if non-nil, specifies that output functions in the"
      " evaluated code should work normally even if PRINTFLAG is nil, in"
      " which case the output is displayed in the echo area."
      "\n"
      "This function preserves the position of point.";
  REGISTER_COMMAND0("eval-buffer", lisp_eval_buffer, "");

  char *lisp_eval_region_doc =
      "Execute the region as Lisp code."
      "When called from programs, expects two arguments,"
      "giving starting and ending indices in the current buffer"
      "of the text to be executed."
      "Programs can pass third argument PRINTFLAG which controls output:"
      " a value of nil means discard it; anything else is stream for printing "
      "it."
      " See Info node `(elisp)Output Streams' for details on streams."
      "Also the fourth argument READ-FUNCTION, if non-nil, is used"
      "instead of `read' to read each expression.  It gets one argument"
      "which is the input stream for reading characters."
      "\n"
      "This function does not move point.";
  REGISTER_COMMAND0("eval-region", lisp_eval_region, "");

  // Arg
  char *lisp_universal_argument_doc =
      "Begin a numeric argument for the following command."
      "Digits or minus sign following \\[universal-argument] make up the "
      "numeric argument."
      "\\[universal-argument] following the digits or minus sign ends the "
      "argument."
      "\\[universal-argument] without digits or minus sign provides 4 as "
      "argument."
      "Repeating \\[universal-argument] without digits or minus sign"
      " multiplies the argument by 4 each time."
      "For some commands, just \\[universal-argument] by itself serves as a "
      "flag"
      "that is different in effect from any particular numeric argument."
      "These commands include \\[set-mark-command] and \\[start-kbd-macro].";
  lisp_c_define_gsubr("prefix-numeric-value", 1, 0, 0,
                      lisp_prefix_numeric_value);
  REGISTER_COMMAND0("universal-argument", lisp_universal_argument, "");

  char *lisp_negative_argument_doc =
      "Begin a negative numeric argument for the next command."
      "\\[universal-argument] following digits or minus sign ends the "
      "argument.";
  REGISTER_COMMAND0("negative-argument", lisp_negative_argument, "");

  char *lisp_digit_argument_doc =
      "Part of the numeric argument for the next command."
      ""
      "\\[universal-argument] following digits or minus sign ends the "
      "argument.";
  REGISTER_COMMAND0("digit-argument", lisp_digit_argument, "");

  init_interactive_system();
  lisp_c_define_gsubr("interactive", 1, 0, 0, lisp_interactive);
  lisp_c_define_gsubr("call-interactively", 1, 0, 0, lisp_call_interactively);
  lisp_c_define_gsubr("called-interactively-p", 0, 0, 0,
                      lisp_called_interactively_p);
  lisp_c_define_gsubr("interactive-form", 1, 0, 0, lisp_interactive_form);
  lisp_c_define_gsubr("commandp", 1, 0, 0, lisp_commandp);
  lisp_c_define_gsubr("command-names", 0, 0, 0, lisp_command_names_primitive);

  // Buffer
  lisp_c_define_gsubr("buffer?", 1, 0, 0, buffer_p);

  char *lisp_switch_to_buffer_doc =
      "Display buffer BUFFER-OR-NAME in the selected window."
      "\n"
      "WARNING: This is NOT the way to work on another buffer temporarily"
      "within a Lisp program!  Use `set-buffer' instead.  That avoids"
      "messing with the `window-buffer' correspondences."
      "\n"
      "If the selected window cannot display the specified buffer"
      "because it is a minibuffer window or strongly dedicated to"
      "another buffer, call `pop-to-buffer' to select the buffer in"
      "another window.  In interactive use, if the selected window is"
      "strongly dedicated to its buffer, the value of the option"
      "`switch-to-buffer-in-dedicated-window' specifies how to proceed."
      "\n"
      "If called interactively, read the buffer name using `read-buffer'."
      "The variable `confirm-nonexistent-file-or-buffer' determines"
      "whether to request confirmation before creating a new buffer."
      "See `read-buffer' for features related to input and completion"
      "of buffer names."
      "\n"
      "BUFFER-OR-NAME may be a buffer, a string (a buffer name), or nil."
      "If BUFFER-OR-NAME is a string that does not identify an existing"
      "buffer, create a buffer with that name.  If BUFFER-OR-NAME is"
      "nil, switch to the buffer returned by `other-buffer'."
      "\n"
      "If optional argument NORECORD is non-nil, do not put the buffer"
      "at the front of the buffer list, and do not make the window"
      "displaying it the most recently selected one."
      "\n"
      "If optional argument FORCE-SAME-WINDOW is non-nil, the buffer"
      "must be displayed in the selected window when called"
      "non-interactively; if that is impossible, signal an error rather"
      "than calling `pop-to-buffer'.  It has no effect when the option"
      "`switch-to-buffer-obey-display-actions' is non-nil."
      "\n"
      "The option `switch-to-buffer-preserve-window-point' can be used"
      "to make the buffer appear at its last position in the selected"
      "window."
      "\n"
      "If the option `switch-to-buffer-obey-display-actions' is non-nil,"
      "run the function `pop-to-buffer-same-window' instead."
      "This may display the buffer in another window as specified by"
      "`display-buffer-overriding-action', `display-buffer-alist' and"
      "other display related variables.  If this results in displaying"
      "the buffer in the selected window, window start and point are adjusted"
      "as prescribed by the option `switch-to-buffer-preserve-window-point'."
      "Otherwise, these are left alone."
      "\n"
      "In either case, call `display-buffer-record-window' to avoid disrupting"
      "a sequence of `display-buffer' operations using this window."
      "\n"
      "Return the buffer switched to.";
  REGISTER_COMMAND("switch-to-buffer", lisp_switch_to_buffer, "B");

  char *lisp_kill_buffer_doc =
      "Kill the buffer specified by BUFFER-OR-NAME."
      "The argument may be a buffer or the name of an existing buffer."
      "Argument nil or omitted means kill the current buffer.  Return t if the"
      "buffer is actually killed, nil otherwise."
      "\n"
      "The functions in `kill-buffer-query-functions' are called with the"
      "buffer to be killed as the current buffer.  If any of them returns nil,"
      "the buffer is not killed. TODO The hook `kill-buffer-hook' is run "
      "before the"
      "buffer is actually killed.  The buffer being killed will be current"
      "while the hook is running.  Functions called by any of these hooks are"
      "supposed to not change the current buffer.  Neither hook is run for"
      "internal or temporary buffers created by `get-buffer-create' or"
      "`generate-new-buffer' with argument INHIBIT-BUFFER-HOOKS non-nil."
      "\n"
      "Any processes that have this buffer as the `process-buffer' are killed"
      "with SIGHUP.  This function calls `replace-buffer-in-windows' for"
      "cleaning up all windows currently displaying the buffer to be killed.";
  REGISTER_COMMAND("kill-buffer", lisp_kill_buffer, "b");
  char *lisp_kill_buffer_and_window_doc =
      "Kill the current buffer and close its displayed windows, preserving "
      "each frame.";
  REGISTER_COMMAND0("kill-buffer-and-window", lisp_kill_buffer_and_window, "");

  char *lisp_kill_current_buffer_doc =
      "Kill the current buffer."
      "When called in the minibuffer, get out of the minibuffer"
      "using `abort-recursive-edit'."
      "\n"
      "This is like `kill-this-buffer', but it doesn't have to be invoked"
      "via the menu bar, and pays no attention to the menu-bar's frame.";
  REGISTER_COMMAND0("kill-current-buffer", lisp_kill_current_buffer, "");

  lisp_c_define_gsubr("buffer-name", 0, 1, 0, lisp_buffer_name);
  lisp_c_define_gsubr("buffer-live-p", 1, 0, 0, lisp_buffer_live_p);
  lisp_c_define_gsubr("buffer-list", 0, 0, 0, lisp_buffer_list);
  lisp_c_define_gsubr("other-buffer", 0, 0, 0, lisp_other_buffer);
  lisp_c_define_gsubr("get-buffer", 1, 0, 0, lisp_get_buffer);
  lisp_c_define_gsubr("get-buffer-create", 1, 0, 0, lisp_get_buffer_create);
  lisp_c_define_gsubr("current-buffer", 0, 0, 0, lisp_current_buffer);

  char *lisp_next_buffer_doc =
      "In selected window switch to ARGth next buffer."
      "Call `switch-to-next-buffer' unless the selected window is the"
      "minibuffer window or is dedicated to its buffer.";
  REGISTER_COMMAND("next-buffer", lisp_next_buffer, "");

  char *lisp_previous_buffer_doc =
      "In selected window switch to ARGth previous buffer."
      "Call `switch-to-prev-buffer' unless the selected window is the"
      "minibuffer window or is dedicated to its buffer.";
  REGISTER_COMMAND("previous-buffer", lisp_previous_buffer, "");

  char *lisp_append_to_buffer_doc =
      "Append to specified BUFFER the text of the region."
      "The text is inserted into that buffer before its point."
      "BUFFER can be a buffer or the name of a buffer; this"
      "function will create BUFFER if it doesn't already exist."
      "\n"
      "When calling from a program, give three arguments:"
      "BUFFER (or buffer name), START and END."
      "START and END specify the portion of the current buffer to be copied.";
  REGISTER_COMMAND_1_2("append-to-buffer", lisp_append_to_buffer,
                       "BAppend to buffer: \nr");

  lisp_c_define_gsubr("buffer-file-name", 0, 1, 0, lisp_buffer_file_name);

  // Minor modes
  lisp_c_define_gsubr("enable-minor-mode", 1, 1, 0, lisp_enable_minor_mode);
  lisp_c_define_gsubr("disable-minor-mode", 1, 1, 0, lisp_disable_minor_mode);
  lisp_c_define_gsubr("minor-mode-active?", 1, 1, 0, lisp_minor_mode_active_p);
  lisp_c_define_gsubr("active-minor-modes-list", 0, 1, 0,
                      lisp_active_minor_modes_list);

  // Window
  lisp_c_define_gsubr("window?", 1, 0, 0, window_p);
  lisp_c_define_gsubr("window-live-p", 1, 0, 0, lisp_window_live_p);
  lisp_c_define_gsubr("selected-window", 0, 0, 0, lisp_selected_window);
  lisp_c_define_gsubr("minibuffer-window", 0, 0, 0, lisp_minibuffer_window);
  lisp_c_define_gsubr("window-buffer", 0, 1, 0, lisp_window_buffer);
  lisp_c_define_gsubr("window-point", 0, 1, 0, lisp_window_point);
  lisp_c_define_gsubr("window-start", 0, 1, 0, lisp_window_start);
  lisp_c_define_gsubr("window-end", 0, 2, 0, lisp_window_end);
  lisp_c_define_gsubr("buffer-modified-p", 0, 1, 0, lisp_buffer_modified_p);
  lisp_c_define_gsubr("set-buffer-modified-p", 1, 0, 0,
                      lisp_set_buffer_modified_p);
  lisp_c_define_gsubr("vc-refresh-state", 0, 0, 0, lisp_vc_refresh_state);
  init_modeline_bindings();
  lisp_c_define_gsubr("set-window-point", 2, 0, 0, lisp_set_window_point);
  lisp_c_define_gsubr("window-list", 0, 0, 0, lisp_window_list);

  lisp_c_define_gsubr("next-window", 0, 2, 0, lisp_next_window);
  lisp_c_define_gsubr("previous-window", 0, 2, 0, lisp_previous_window);
  lisp_c_define_gsubr("select-window", 1, 0, 0, lisp_select_window);
  lisp_c_define_gsubr("window-pixel-width", 0, 1, 0, lisp_window_pixel_width);
  lisp_c_define_gsubr("window-pixel-height", 0, 1, 0, lisp_window_pixel_height);
  lisp_c_define_gsubr("window-min-pixel-width", 0, 1, 0,
                      lisp_window_min_pixel_width);
  lisp_c_define_gsubr("window-min-pixel-height", 0, 1, 0,
                      lisp_window_min_pixel_height);

  lisp_c_define_gsubr("minibuffer-window?", 0, 1, 0, lisp_minibuffer_window_p);
  lisp_c_define_gsubr("set-window-buffer", 2, 0, 0, lisp_set_window_buffer);

  char *lisp_fit_window_to_buffer_doc =
      "Adjust size of WINDOW to display its buffer's contents exactly."
      "WINDOW must be a live window and defaults to the selected one."
      "\n"
      "If WINDOW is part of a vertical combination, adjust WINDOW's"
      "height.  The new height is calculated from the actual height of"
      "the accessible portion of its buffer.  The optional argument"
      "MAX-HEIGHT specifies a maximum height and defaults to the height"
      "of WINDOW's frame.  The optional argument MIN-HEIGHT specifies a"
      "minimum height and defaults to `window-min-height'.  Both"
      "MAX-HEIGHT and MIN-HEIGHT are specified in lines and include mode"
      "and header line and a bottom divider, if any."
      "\n"
      "If WINDOW is part of a horizontal combination and the value of"
      "the option `fit-window-to-buffer-horizontally' is non-nil, adjust"
      "WINDOW's width.  The new width of WINDOW is calculated from the"
      "maximum length of its buffer's lines that follow the current"
      "start position of WINDOW.  The optional argument MAX-WIDTH"
      "specifies a maximum width and defaults to the width of WINDOW's"
      "frame.  The optional argument MIN-WIDTH specifies a minimum width"
      "and defaults to `window-min-width'.  Both MAX-WIDTH and MIN-WIDTH"
      "are specified in columns and include fringes, margins, a"
      "scrollbar and a vertical divider, if any."
      "\n"
      "Optional argument PRESERVE-SIZE non-nil means to preserve the"
      "size of WINDOW (see `window-preserve-size')."
      "\n"
      "Fit pixelwise if the option `window-resize-pixelwise' is non-nil."
      "If WINDOW is its frame's root window and the option"
      "`fit-frame-to-buffer' is non-nil, call `fit-frame-to-buffer' to"
      "adjust the frame's size."
      "\n"
      "Note that even if this function makes WINDOW large enough to show"
      "_all_ parts of its buffer you might not see the first part when"
      "WINDOW was scrolled.  If WINDOW is resized horizontally, you will"
      "not see the top of its buffer unless WINDOW starts at its minimum"
      "accessible position.";
  REGISTER_COMMAND("fit-window-to-buffer", lisp_fit_window_to_buffer, "");

  lisp_c_define_gsubr("get-buffer-window", 1, 0, 0, lisp_get_buffer_window);

  // Keymap
  lisp_c_define_gsubr("keymap?", 1, 0, 0, keymap_p);

  char *lisp_keymap_global_set_doc =
      "Give KEY a global binding as COMMAND."
      "When called interactively, KEY is a key sequence.  When called from"
      "Lisp, KEY is a string that must satisfy `key-valid-p'."
      "\n"
      "COMMAND is the command definition to use.  When called interactively,"
      "this function prompts for COMMAND and accepts only names of known"
      "commands, i.e., symbols that satisfy the `commandp' predicate.  When"
      "called from Lisp, COMMAND can be anything that `keymap-set' accepts"
      "as its DEFINITION argument."
      "\n"
      "If COMMAND is a string (which can only happen when this function is"
      "called from Lisp), it must satisfy `key-valid-p'."
      ""
      "The `key-description' convenience function converts a simple"
      "string of characters to an equivalent form that is acceptable for"
      "COMMAND."
      "\n"
      "Note that if KEY has a local binding in the current buffer,"
      "that local binding will continue to shadow any global binding"
      "that you make with this function.";
  lisp_c_define_gsubr("keymap-global-set", 2, 0, 0, lisp_keymap_global_set);
  {
    Lisp proc = lisp_variable_ref(lisp_c_lookup("keymap-global-set"));
    lisp_set_procedure_property_x(
        proc, lisp_from_utf8_symbol("documentation"),
        lisp_from_utf8_string(lisp_keymap_global_set_doc));
  }
  lisp_c_define_gsubr("keymap-global-unset", 1, 0, 0, lisp_keymap_global_unset);
  lisp_c_define_gsubr("keychord-documentation", 1, 0, 0,
                      lisp_keychord_documentation);
  lisp_c_define_gsubr("keychord-binding-command", 1, 0, 0,
                      lisp_keychord_binding_command);
  lisp_c_define_gsubr("keychord-process-key", 1, 0, 0,
                      lisp_keychord_process_key);
  lisp_c_define_gsubr("keychord-process-key-action", 2, 0, 0,
                      lisp_keychord_process_key_with_action);
  lisp_c_define_gsubr("keychord-bindings", 0, 0, 0, lisp_keychord_bindings);
  lisp_c_define_gsubr("keychord-current-prefix-bindings", 0, 0, 0,
                      lisp_keychord_current_prefix_bindings);
  lisp_c_define_gsubr("which-key-call-command-at-point", 0, 0, 0,
                      lisp_which_key_call_command_at_point);
  lisp_c_define_gsubr("which-key-render-prefix", 2, 0, 0,
                      lisp_which_key_render_prefix);

  // Movement
  REGISTER_COMMAND("forward-char", lisp_forward_char, "p");
  REGISTER_COMMAND("backward-char", lisp_backward_char, "p");
  REGISTER_COMMAND("line-move", lisp_line_move, "p");
  REGISTER_COMMAND("line-move-logical", lisp_line_move_logical, "p");
  REGISTER_COMMAND("line-move-visual", lisp_line_move_visual, "p");
  REGISTER_COMMAND("next-line", lisp_next_line, "p");
  REGISTER_COMMAND("previous-line", lisp_previous_line, "p");
  REGISTER_COMMAND("next-logical-line", lisp_next_logical_line, "p");
  REGISTER_COMMAND("previous-logical-line", lisp_previous_logical_line, "p");

  char *lisp_forward_word_doc =
      "Move point forward ARG words (backward if ARG is negative)."
      "If ARG is omitted or nil, move point forward one word."
      "Normally returns t."
      "If an edge of the buffer or a field boundary is reached, point is"
      "left there and the function returns nil.  Field boundaries are not"
      "noticed if `inhibit-field-text-motion' is non-nil."
      "\n"
      "The word boundaries are normally determined by the buffer's syntax"
      "table and character script (according to `char-script-table'), but"
      "`find-word-boundary-function-table', such as set up by `subword-mode',"
      "can change that.  If a Lisp program needs to move by words determined"
      "strictly by the syntax table, it should use `forward-word-strictly'"
      "instead.  See Info node `(elisp) Word Motion' for details.";
  REGISTER_COMMAND("forward-word", lisp_forward_word, "p");

  char *lisp_backward_word_doc =
      "Move backward until encountering the beginning of a word."
      "With argument ARG, do this that many times."
      "If ARG is omitted or nil, move point backward one word."
      "\n"
      "The word boundaries are normally determined by the buffer's"
      "syntax table and character script (according to"
      "`char-script-table'), but `find-word-boundary-function-table',"
      "such as set up by `subword-mode', can change that.  If a Lisp"
      "program needs to move by words determined strictly by the syntax"
      "table, it should use `backward-word-strictly' instead.  See Info"
      "node `(elisp) Word Motion' for details.";
  REGISTER_COMMAND("backward-word", lisp_backward_word, "p");

  char *lisp_forward_paragraph_doc =
      "Move forward to end of paragraph."
      "With argument ARG, do it ARG times;"
      "a negative argument ARG = -N means move backward N paragraphs."
      "\n"
      "A line which `paragraph-start' matches either separates paragraphs"
      "\(if `paragraph-separate' matches it also) or is the first line of a "
      "paragraph."
      "A paragraph end is the beginning of a line which is not part of the "
      "paragraph"
      "to which the end of the previous line belongs, or the end of the buffer."
      "Returns the count of paragraphs left to move.";
  REGISTER_COMMAND("forward-paragraph", lisp_forward_paragraph, "p");

  char *lisp_backward_paragraph_doc =
      "Move backward to start of paragraph."
      "With argument ARG, do it ARG times;"
      "a negative argument ARG = -N means move forward N paragraphs."
      "\n"
      "A paragraph start is the beginning of a line which is a"
      "`paragraph-start' or which is ordinary text and follows a"
      "`paragraph-separate'ing line; except: if the first real line of a"
      "paragraph is preceded by a blank line, the paragraph starts at that"
      "blank line."
      "\n"
      "See `forward-paragraph' for more information.";
  REGISTER_COMMAND("backward-paragraph", lisp_backward_paragraph, "p");

  REGISTER_COMMAND("forward-page", lisp_forward_page, "p");
  REGISTER_COMMAND("backward-page", lisp_backward_page, "p");
  REGISTER_COMMAND("mark-page", lisp_mark_page, "p");
  REGISTER_COMMAND("count-lines-page", lisp_count_lines_page, "p");

  REGISTER_COMMAND("beginning-of-line", lisp_beginning_of_line, "p");
  REGISTER_COMMAND("end-of-line", lisp_end_of_line, "p");
  REGISTER_COMMAND("beginning-of-visual-line", lisp_beginning_of_visual_line,
                   "p");
  REGISTER_COMMAND("end-of-visual-line", lisp_end_of_visual_line, "p");

  char *lisp_end_of_buffer_doc =
      "Move point to the end of the buffer."
      "With numeric arg N, put point N/10 of the way from the end."
      "If the buffer is narrowed, this command uses the end of the"
      "accessible part of the buffer."
      "\n"
      "Push mark at previous position, unless either a \\[universal-argument] "
      "prefix"
      "is supplied, or Transient Mark mode is enabled and the mark is active.";
  REGISTER_COMMAND("end-of-buffer", lisp_end_of_buffer, "p");

  char *lisp_beginning_of_buffer_doc =
      "Move point to the beginning of the buffer."
      "With numeric arg N, put point N/10 of the way from the beginning."
      "If the buffer is narrowed, this command uses the beginning of the"
      "accessible part of the buffer."
      "\n"
      "Push mark at previous position, unless either a \\[universal-argument] "
      "prefix"
      "is supplied, or Transient Mark mode is enabled and the mark is active.";
  REGISTER_COMMAND("beginning-of-buffer", lisp_beginning_of_buffer, "p");

  // Editing
  lisp_c_define_gsubr("char-or-string?", 1, 0, 0, lisp_char_or_string_p);
  lisp_c_define_gsubr("insert", 0, 0, 1, lisp_monad_insert);
  REGISTER_NATIVE_COMMAND("self-insert-command", lisp_self_insert_command, "p");

  char *lisp_quoted_insert_doc =
      "Read next input character and insert it."
      "This is useful for inserting control characters."
      "With argument, insert ARG copies of the character."
      "\n"
      "If the first character you type is an octal digit, the sequence of"
      "one or more octal digits you type is interpreted to specify a"
      "character code.  Any character that is not an octal digit terminates"
      "the sequence.  If the terminator is a RET, it is discarded; any"
      "other terminator is used itself as input and is inserted."
      "\n"
      "The variable `read-quoted-char-radix' specifies the radix for this "
      "feature;"
      "set it to 10 or 16 to use decimal or hex instead of octal.  If you "
      "change"
      "the radix, the characters interpreted as specifying a character code"
      "change accordingly: 0 to 9 for decimal, 0 to F for hex."
      "\n"
      "this function inserts the character anyway, and"
      "does not handle octal (or decimal or hex) digits specially.  This means"
      "that if you use overwrite mode as your normal editing mode, you can use"
      "this function to insert characters when necessary."
      "\n"
      "In binary overwrite mode, this function does overwrite, and octal"
      "\(or decimal or hex) digits are interpreted as a character code.  This"
      "is intended to be useful for editing binary files.";
  REGISTER_COMMAND("quoted-insert", lisp_quoted_insert, "p");

  char *lisp_delete_backward_char_doc =
      "Delete the previous N characters (following if N is negative)."
      "If Transient Mark mode is enabled, the mark is active, and N is 1,"
      "delete the text in the region and deactivate the mark instead."
      "To disable this, set option `delete-active-region' to nil."
      "\n"
      "Optional second arg KILLFLAG, if non-nil, means to kill (save in"
      "kill ring) instead of delete.  If called interactively, a numeric"
      "prefix argument specifies N, and KILLFLAG is also set if a prefix"
      "argument is used."
      "\n"
      "When killing, the killed text is filtered by"
      "`filter-buffer-substring' before it is saved in the kill ring, so"
      "the actual saved text might be different from what was killed."
      "\n"
      "In Overwrite mode, single character backward deletion may replace"
      "tabs with spaces so as to back over columns, unless point is at"
      "the end of the line.";
  REGISTER_COMMAND("delete-backward-char", lisp_delete_backward_char, "p");

  char *lisp_delete_char_doc =
      "Delete the following N characters (previous if N is negative)."
      "Optional second arg KILLFLAG non-nil means kill instead (save in kill "
      "ring)."
      "Interactively, N is the prefix arg, and KILLFLAG is set if"
      "N was explicitly specified."
      "\n"
      "The command `delete-forward-char' is preferable for interactive use, "
      "e.g."
      "because it respects values of `delete-active-region' and "
      "`overwrite-mode'.";
  REGISTER_COMMAND("delete-char", lisp_delete_char, "p");

  char *lisp_delete_blank_lines_doc =
      "On blank line, delete all surrounding blank lines, leaving just one."
      "On isolated blank line, delete that one."
      "On nonblank line, delete any immediately following blank lines.";
  REGISTER_COMMAND0("delete-blank-lines", lisp_delete_blank_lines, "");


  char *lisp_back_to_indentation_doc =
      "Move point to the first non-whitespace character on this line.";
  REGISTER_COMMAND0("back-to-indentation", lisp_back_to_indentation, "");
  REGISTER_COMMAND("read-only-mode", lisp_read_only_mode, "p");
  REGISTER_COMMAND("set-goal-column", lisp_set_goal_column, "p");
  REGISTER_COMMAND("save-buffer", lisp_save_buffer, "p");
  REGISTER_COMMAND("newline", my_lisp_newline, "p");
  REGISTER_COMMAND("beginning-of-defun", lisp_beginning_of_defun, "p");
  REGISTER_COMMAND("end-of-defun", lisp_end_of_defun, "p");
  REGISTER_COMMAND("open-line", lisp_open_line, "p");
  REGISTER_COMMAND("split-line", lisp_split_line, "p");
  REGISTER_COMMAND("capitalize-word", lisp_capitalize_word, "p");
  REGISTER_COMMAND("downcase-word", lisp_downcase_word, "p");
  REGISTER_COMMAND("upcase-word", lisp_upcase_word, "p");

  // Transpose
  REGISTER_COMMAND("transpose-chars", lisp_transpose_chars, "p");
  REGISTER_COMMAND("transpose-words", lisp_transpose_words, "p");
  REGISTER_COMMAND("transpose-lines", lisp_transpose_lines, "p");

  // List
  REGISTER_COMMAND("forward-list", lisp_forward_list, "p");
  REGISTER_COMMAND("backward-list", lisp_backward_list, "p");
  REGISTER_COMMAND("down-list", lisp_down_list, "p");

  // Sexps

  REGISTER_COMMAND("forward-sexp", lisp_forward_sexp, "p");
  REGISTER_COMMAND("backward-sexp", lisp_backward_sexp, "p");
  REGISTER_COMMAND("kill-sexp", lisp_kill_sexp, "p");
  REGISTER_COMMAND("mark-sexp", lisp_mark_sexp, "p");

  // Kill/yank
  REGISTER_COMMAND("kill-line", lisp_kill_line, "p");
  REGISTER_COMMAND("kill-word", lisp_kill_word, "p");
  REGISTER_COMMAND2("kill-region", lisp_kill_region, "r");
  REGISTER_COMMAND("copy-region-as-kill", lisp_copy_region_as_kill, "p");
  REGISTER_COMMAND("yank", lisp_yank, "p");
  REGISTER_COMMAND("duplicate-line", lisp_duplicate_line, "p");
  REGISTER_COMMAND("duplicate-region", lisp_duplicate_region, "p");
  REGISTER_COMMAND("duplicate-dwim", lisp_duplicate_dwim, "p");
  REGISTER_COMMAND("backward-kill-word", lisp_backward_kill_word, "p");

  // Region
  REGISTER_COMMAND("set-mark-command", lisp_set_mark_command, "P");
  lisp_c_define_gsubr("procedure-name", 1, 0, 0,
                      lisp_command_procedure_name);
  lisp_c_define_gsubr("set-mark", 1, 0, 0, lisp_set_mark);

  char *lisp_exchange_point_and_mark_doc =
      "Put the mark where point is now, and point where the mark is now."
      "This command works even when the mark is not active, and it reactivates"
      "the mark unless `exchange-point-and-mark-highlight-region' is nil."
      "\n"
      "If Transient Mark mode is on, a prefix ARG deactivates the mark if it is"
      "active, and otherwise avoids reactivating it.  However, if"
      "`exchange-point-and-mark-highlight-region' is nil, then using a prefix"
      "argument does reactivate the mark; effectively, when Transient Mark mode"
      "is on, setting `exchange-point-and-mark-highlight-region' to nil swaps"
      "the meanings of the presence and absence of a prefix argument."
      "\n"
      "If Transient Mark mode is off, a prefix ARG enables Transient Mark mode"
      "temporarily.";
  REGISTER_COMMAND("exchange-point-and-mark", lisp_exchange_point_and_mark,
                   "p");

  char *lisp_delete_region_doc =
      "Delete the text between START and END."
      "If called interactively, delete the region between point and mark."
      "This command deletes buffer text without modifying the kill ring.";
  REGISTER_COMMAND2("delete-region", lisp_delete_region, "r");

  REGISTER_COMMAND("exit-recursive-edit", lisp_exit_recursive_edit, "p");

  // TODO Continue making stuff interactive from HERE

  lisp_c_define_gsubr("activate-mark", 0, 0, 0, lisp_activate_mark);
  lisp_c_define_gsubr("deactivate-mark", 0, 0, 0, lisp_deactivate_mark);

  // Windows
  lisp_c_define_gsubr("split-window-below", 0, 1, 0, lisp_split_window_below);
  lisp_c_define_gsubr("split-window-right", 0, 1, 0, lisp_split_window_right);
  lisp_c_define_gsubr("delete-window", 0, 1, 0, lisp_delete_window);
  lisp_c_define_gsubr("delete-other-windows", 0, 1, 0,
                      lisp_delete_other_windows);
  lisp_c_define_gsubr("other-window", 0, 1, 0, lisp_other_window);
  lisp_c_define_gsubr("balance-windows", 0, 1, 0, lisp_balance_windows);
  lisp_c_define_gsubr("enlarge-window", 0, 1, 0, lisp_enlarge_window);
  lisp_c_define_gsubr("recenter", 0, 1, 0, lisp_recenter);
  lisp_c_define_gsubr("recenter-top-bottom", 0, 1, 0, lisp_recenter_top_bottom);
  lisp_c_define_gsubr("scroll-down-command", 0, 1, 0, lisp_scroll_down_command);
  lisp_c_define_gsubr("scroll-up-command", 0, 1, 0, lisp_scroll_up_command);
  lisp_c_define_gsubr("scroll-other-window", 0, 1, 0, lisp_scroll_other_window);
  lisp_c_define_gsubr("scroll-other-window-down", 0, 1, 0,
                      lisp_scroll_other_window_down);
  lisp_c_define_gsubr("move-to-window-line", 0, 1, 0, lisp_move_to_window_line);
  lisp_c_define_gsubr("move-to-window-line-top-bottom", 0, 1, 0,
                      lisp_move_to_window_line_top_bottom);

  // Query functions
  lisp_c_define_gsubr("point", 0, 0, 0, lisp_point);
  lisp_c_define_gsubr("point-min", 0, 0, 0, lisp_point_min);
  lisp_c_define_gsubr("point-max", 0, 0, 0, lisp_point_max);
  lisp_c_define_gsubr("mark", 0, 0, 0, lisp_mark);
  lisp_c_define_gsubr("mark-active?", 0, 0, 0, lisp_mark_active_p);
  /* lisp_c_define_gsubr("buffer-size",                    0, 0, 0,
   * lisp_buffer_size); */
  lisp_c_define_gsubr("buffer-size", 0, 1, 0, lisp_buffer_size);
  lisp_c_define_gsubr("buffer-size-current", 0, 0, 0, lisp_buffer_size_current);
  lisp_c_define_gsubr("current-column", 0, 0, 0, lisp_current_column);
  /* Preserve host reflection while compiled scalar calls use exact C ABI
   * imports. The compiler resolves these before emitting module bodies. */
  static const struct {
    const char *name;
    int64_t (*query)(void);
  } native_queries[] = {
      {"point", native_point},
      {"point-min", native_point_min},
      {"point-max", native_point_max},
      {"mark", native_mark},
      {"buffer-size-current", native_point_max},
      {"current-column", native_current_column},
  };
  for (size_t i = 0; i < sizeof(native_queries) / sizeof(native_queries[0]);
       ++i)
    if (!glemax_monad_image_publish_i64_query(lisp_monad_image(),
                                              native_queries[i].name,
                                              native_queries[i].query))
      lisp_errorf("native-query", "cannot publish %s", native_queries[i].name);
  static const struct {
    const char *name;
    double (*query)(void);
  } native_float_queries[] = {
      {"monotonic-time", monotonic_time_now},
      {"current-time", wall_clock_now},
      {"float-time", wall_clock_now},
      {"timer-last-activity-time", lisp_last_activity_time},
  };
  for (size_t i = 0;
       i < sizeof(native_float_queries) / sizeof(native_float_queries[0]); ++i)
    if (!glemax_monad_image_publish_f64_query(lisp_monad_image(),
                                              native_float_queries[i].name,
                                              native_float_queries[i].query))
      lisp_errorf("native-query", "cannot publish %s",
                  native_float_queries[i].name);
  lisp_c_define_gsubr("line-beginning-position", 0, 1, 0,
                      lisp_line_beginning_position);
  lisp_c_define_gsubr("line-end-position", 0, 1, 0, lisp_line_end_position);

  // Buffer content
  lisp_c_define_gsubr("buffer-substring", 2, 0, 0, lisp_buffer_substring);
  lisp_c_define_gsubr("%buffer-search-regexp", 3, 5, 0,
                      lisp_buffer_search_regexp);
  lisp_c_define_gsubr("%file-search-regexp", 3, 0, 0, lisp_file_search_regexp);
  lisp_c_define_gsubr("char-after", 0, 1, 0, lisp_char_after);
  lisp_c_define_gsubr("char-before", 0, 1, 0, lisp_char_before);
  lisp_c_define_gsubr("symbol-at-point", 0, 0, 0, lisp_symbol_at_point);
  {
    Lisp procedure = lisp_variable_ref(lisp_c_lookup("symbol-at-point"));
    lisp_set_procedure_property_x(
        procedure, lisp_from_utf8_symbol("documentation"),
        lisp_from_utf8_string(
            "Return the symbol at or immediately before point, or nil."));
    lisp_drop(&procedure);
  }

  // Message
  lisp_c_define_gsubr("message", 1, 0, 1, lisp_message);
  lisp_c_define_gsubr("message-with-text-property", 3, 0, 0,
                      lisp_message_with_text_property);
  lisp_c_define_gsubr("message-apply-text-property-range", 4, 0, 0,
                      lisp_message_apply_text_property_range);
  lisp_c_define_gsubr("current-command-key", 0, 0, 0, lisp_current_command_key);

  // Theme
  char *lisp_load_theme_doc =
      "Load Custom theme named THEME from its file and possibly enable it."
      "The theme file is named THEME-theme.el, in one of the directories"
      "specified by `custom-theme-load-path'."
      "\n"
      "Normally, this function also enables THEME.  If optional arg"
      "NO-ENABLE is non-nil, load the theme but don't enable it, unless"
      "the theme was already enabled."
      "\n"
      "Note that enabling THEME does not disable any other"
      "already-enabled themes.  If THEME is enabled, it has the highest"
      "precedence (after `user') among enabled themes.  To disable other"
      "themes, use `disable-theme'."
      "\n"
      "This function is normally called through Customize when setting"
      "`custom-enabled-themes'.  If used directly in your init file, it"
      "should be called with a non-nil NO-CONFIRM argument, or after"
      "`custom-safe-themes' has been loaded."
      "\n"
      "Return t if THEME was successfully loaded, nil otherwise.";
  REGISTER_COMMAND("load-theme", lisp_load_theme, "");

  char *lisp_disable_theme_doc =
      "Disable all variable and face settings defined by THEME."
      "See `custom-enabled-themes' for a list of enabled themes."
      "\n"
      "After THEME has been disabled, runs `disable-theme-functions'.";
  REGISTER_COMMAND("disable-theme", lisp_disable_theme, "");

  ASSERT_SUBR3(lisp_describe_key_briefly);
  lisp_c_define_gsubr("describe-key-briefly", 0, 3, 0,
                      lisp_describe_key_briefly);
  lisp_c_define_gsubr("help-display-report", 1, 0, 0, lisp_help_display_report);
  lisp_c_define_gsubr("%help-function-documentation", 1, 0, 0,
                      lisp_help_function_documentation);
  lisp_c_define_gsubr("%find-library-in-path", 2, 0, 0,
                      lisp_find_library_in_path);
  lisp_c_define_gsubr("%definition-source-location", 1, 0, 0,
                      lisp_definition_source_location);
  lisp_c_define_gsubr("%definition-source-buffer-position", 1, 0, 0,
                      lisp_definition_source_buffer_position);
  lisp_c_define_gsubr("%native-function-source-buffer-position", 1, 0, 0,
                      lisp_native_function_source_buffer_position);
  lisp_c_define_gsubr("%buffer-set-read-only", 1, 0, 0,
                      lisp_buffer_set_read_only);
  lisp_c_define_gsubr("%function-type-search-candidates", 0, 0, 0,
                      lisp_function_type_search_candidates);
  lisp_c_define_gsubr("%function-type-search-results", 1, 0, 0,
                      lisp_function_type_search_results);
  lisp_c_define_gsubr("%find-function-completion-candidates", 0, 0, 0,
                      lisp_find_function_completion_candidates);
  lisp_c_define_gsubr("%find-variable-completion-candidates", 0, 0, 0,
                      lisp_find_variable_completion_candidates);
  lisp_c_define_gsubr("%backtrace-details", 0, 0, 0, lisp_backtrace_details);
  lisp_c_define_gsubr("%backtrace-describe-frame", 0, 0, 0,
                      lisp_backtrace_describe_frame);
  lisp_c_define_gsubr("%backtrace-visit-frame", 0, 0, 0,
                      lisp_backtrace_visit_frame);
  lisp_c_define_gsubr("help-find-source", 0, 0, 0, lisp_help_find_source);
  finish_command("help-find-source", "", lisp_help_find_source_doc);
  lisp_register_native_command("help-find-source",
                               lisp_help_find_source_native);
  lisp_c_define_gsubr("apropos-documentation", 0, 1, 0,
                      lisp_apropos_documentation);
  finish_command("apropos-documentation", "", lisp_apropos_documentation_doc);
  lisp_register_native_command("apropos-documentation",
                               lisp_apropos_documentation_native);
  finish_command("describe-key-briefly", "", lisp_describe_key_briefly_doc);
  lisp_register_native_command("describe-key-briefly",
                               lisp_describe_key_briefly_native);
  REGISTER_COMMAND("describe-face", lisp_describe_face, "");
  REGISTER_COMMAND("describe-variable", lisp_describe_variable, "");
  REGISTER_COMMAND_BODY("describe-function", lisp_describe_function, 0, 0, 0,
                        "");
  lisp_c_define_gsubr("%describe-function-by-name", 1, 0, 0,
                      lisp_describe_function_by_name);
  lisp_c_define_gsubr("%describe-variable-by-name", 1, 0, 0,
                      lisp_describe_variable_by_name);
  lisp_c_define_gsubr("%helpful-describe-procedure", 1, 0, 0,
                      lisp_helpful_describe_procedure);
  lisp_c_define_gsubr("variable-completion-cache-builds", 0, 0, 0,
                      lisp_variable_completion_cache_builds);
  lisp_c_define_gsubr("function-completion-cache-builds", 0, 0, 0,
                      lisp_function_completion_cache_builds);

  /* Legacy source-loader block retained only as migration history.  The
   * persistent Monad image is the sole extension-language owner. */
  if (0) {
    {
      TRACE_SCOPE(TRACE_MONAD_SUBR);
      lisp_c_eval_string("(catch #t"
                         "  (lambda () (primitive-load \"./lisp/subr.mon\"))"
                         "  (lambda (key . args)"
                         "    (display \"Error loading subr.mon: \") (display "
                         "key) (display \" \") (display args) (newline)))");
    }
  }

  /* Core variables are available to the compatibility library while it is
   * being preloaded.  Defining them after subr.mon made batch startup
   * report an unrelated unbound `prefix-arg` failure. */
  lisp_c_define("prefix-arg", LISP_NIL);
  lisp_c_define("current-prefix-arg", LISP_NIL);
  lisp_c_define("kill-glemax-hook", LISP_NIL);

  // NOTE Preload everything BEFORE loading user init file
  register_native_commands();
  if (lisp_monad_core_disabled()) {
    fprintf(stderr,
            "glemax: Monad core disabled; skipped shipped Monad libraries "
            "and user init (set GLEMAX_DISABLE_MONAD_CORE=1 to opt out)\n");
  } else {
    {
      TRACE_SCOPE(TRACE_PRE_LISP);
      preload_lisp();
    }
    {
      TRACE_SCOPE(TRACE_PRE_PROGMODE);
      preload_progmodes();
    }
  }

  /* Batch sessions are hermetic, except the one that bakes the image a
   * windowed session will start from. */
  bool load_init = !batch_mode || lisp_core_recording_image();
  if (load_init && !lisp_monad_core_disabled()) {
    Lisp init = lisp_variable_ref(lisp_c_lookup("user-init-file"));
    if (lisp_is_string(init)) {
      char *path = lisp_to_locale_string(init);
      if (path) {
        if (!lisp_load_monad_file(path)) {
          /* A broken user init must not take down the editor.  The
           * Monad image already emitted the source/form diagnostic;
           * keep startup alive and leave a concise Emacs-style
           * breadcrumb in the echo area and *Messages*. */
          fprintf(stderr,
                  "glemax: skipped failed user init %s; continuing startup\n",
                  path);
          message("Failed to load user init %s; continuing", path);
        }
        free(path);
      }
    }
  }

  /* Reflection is allowed during startup, where its one-time cost is
   * invisible to the first physical keystroke.  The command loop then uses
   * the coherent host scalar cache instead of crossing the live image ABI
   * for render/input policy on every event. */
  lisp_prime_hot_scalar_cache();
  glemax_monad_image_started(lisp_monad_image());
}

static void register_native_commands(void) {
  /* Publish the zero-allocation keypress entry point for every command whose
   * public wrapper is a thin prefix-state adapter around one native editor
   * operation.  Monad calls and M-x keep using the public wrapper; the
   * physical key loop can invoke the native operation directly while still
   * retaining the canonical command value in the key binding. */
#define REGISTER_NATIVE_ACTION(name, function)                                 \
  lisp_register_native_command((name), (function##_native))
  REGISTER_NATIVE_ACTION("self-insert-command", lisp_self_insert_command);
  lisp_register_native_command("forward-char", lisp_forward_char_native);
  lisp_register_native_command("backward-char", lisp_backward_char_native);
  REGISTER_NATIVE_ACTION("newline", my_lisp_newline);
  REGISTER_NATIVE_ACTION("open-line", lisp_open_line);
  REGISTER_NATIVE_ACTION("split-line", lisp_split_line);
  REGISTER_NATIVE_ACTION("kill-line", lisp_kill_line);
  REGISTER_NATIVE_ACTION("kill-word", lisp_kill_word);
  REGISTER_NATIVE_ACTION("backward-kill-word", lisp_backward_kill_word);
  REGISTER_NATIVE_ACTION("copy-region-as-kill", lisp_copy_region_as_kill);
  REGISTER_NATIVE_ACTION("yank", lisp_yank);
  REGISTER_NATIVE_ACTION("duplicate-line", lisp_duplicate_line);
  REGISTER_NATIVE_ACTION("duplicate-region", lisp_duplicate_region);
  REGISTER_NATIVE_ACTION("duplicate-dwim", lisp_duplicate_dwim);
  REGISTER_NATIVE_ACTION("set-goal-column", lisp_set_goal_column);
  REGISTER_NATIVE_ACTION("read-only-mode", lisp_read_only_mode);
  REGISTER_NATIVE_ACTION("save-buffer", lisp_save_buffer);
  REGISTER_NATIVE_ACTION("delete-char", lisp_delete_char);
  REGISTER_NATIVE_ACTION("delete-backward-char", lisp_delete_backward_char);
  REGISTER_NATIVE_ACTION("capitalize-word", lisp_capitalize_word);
  REGISTER_NATIVE_ACTION("downcase-word", lisp_downcase_word);
  REGISTER_NATIVE_ACTION("upcase-word", lisp_upcase_word);
  REGISTER_NATIVE_ACTION("transpose-chars", lisp_transpose_chars);
  REGISTER_NATIVE_ACTION("transpose-words", lisp_transpose_words);
  REGISTER_NATIVE_ACTION("transpose-lines", lisp_transpose_lines);
  REGISTER_NATIVE_ACTION("forward-list", lisp_forward_list);
  REGISTER_NATIVE_ACTION("backward-list", lisp_backward_list);
  REGISTER_NATIVE_ACTION("down-list", lisp_down_list);
  REGISTER_NATIVE_ACTION("forward-sexp", lisp_forward_sexp);
  REGISTER_NATIVE_ACTION("backward-sexp", lisp_backward_sexp);
  REGISTER_NATIVE_ACTION("kill-sexp", lisp_kill_sexp);
  REGISTER_NATIVE_ACTION("mark-sexp", lisp_mark_sexp);
  REGISTER_NATIVE_ACTION("next-line", lisp_next_line);
  REGISTER_NATIVE_ACTION("previous-line", lisp_previous_line);
  REGISTER_NATIVE_ACTION("line-move", lisp_line_move);
  REGISTER_NATIVE_ACTION("line-move-logical", lisp_line_move_logical);
  REGISTER_NATIVE_ACTION("line-move-visual", lisp_line_move_visual);
  REGISTER_NATIVE_ACTION("next-logical-line", lisp_next_logical_line);
  REGISTER_NATIVE_ACTION("previous-logical-line", lisp_previous_logical_line);
  REGISTER_NATIVE_ACTION("forward-word", lisp_forward_word);
  REGISTER_NATIVE_ACTION("backward-word", lisp_backward_word);
  REGISTER_NATIVE_ACTION("forward-paragraph", lisp_forward_paragraph);
  REGISTER_NATIVE_ACTION("backward-paragraph", lisp_backward_paragraph);
  REGISTER_NATIVE_ACTION("forward-page", lisp_forward_page);
  REGISTER_NATIVE_ACTION("backward-page", lisp_backward_page);
  REGISTER_NATIVE_ACTION("mark-page", lisp_mark_page);
  REGISTER_NATIVE_ACTION("count-lines-page", lisp_count_lines_page);
  REGISTER_NATIVE_ACTION("beginning-of-line", lisp_beginning_of_line);
  REGISTER_NATIVE_ACTION("end-of-line", lisp_end_of_line);
  REGISTER_NATIVE_ACTION("beginning-of-visual-line",
                         lisp_beginning_of_visual_line);
  REGISTER_NATIVE_ACTION("end-of-visual-line", lisp_end_of_visual_line);
  REGISTER_NATIVE_ACTION("beginning-of-buffer", lisp_beginning_of_buffer);
  REGISTER_NATIVE_ACTION("end-of-buffer", lisp_end_of_buffer);
  REGISTER_NATIVE_ACTION("split-window-below", lisp_split_window_below);
  REGISTER_NATIVE_ACTION("split-window-right", lisp_split_window_right);
  REGISTER_NATIVE_ACTION("delete-window", lisp_delete_window);
  REGISTER_NATIVE_ACTION("delete-other-windows", lisp_delete_other_windows);
  REGISTER_NATIVE_ACTION("other-window", lisp_other_window);
  REGISTER_NATIVE_ACTION("balance-windows", lisp_balance_windows);
  REGISTER_NATIVE_ACTION("enlarge-window", lisp_enlarge_window);
  REGISTER_NATIVE_ACTION("recenter", lisp_recenter);
  REGISTER_NATIVE_ACTION("recenter-top-bottom", lisp_recenter_top_bottom);
  REGISTER_NATIVE_ACTION("scroll-down-command", lisp_scroll_down_command);
  REGISTER_NATIVE_ACTION("scroll-up-command", lisp_scroll_up_command);
  REGISTER_NATIVE_ACTION("scroll-other-window", lisp_scroll_other_window);
  REGISTER_NATIVE_ACTION("scroll-other-window-down",
                         lisp_scroll_other_window_down);
  REGISTER_NATIVE_ACTION("move-to-window-line", lisp_move_to_window_line);
  REGISTER_NATIVE_ACTION("move-to-window-line-top-bottom",
                         lisp_move_to_window_line_top_bottom);
  REGISTER_NATIVE_ACTION("next-buffer", lisp_next_buffer);
  REGISTER_NATIVE_ACTION("previous-buffer", lisp_previous_buffer);
  REGISTER_NATIVE_ACTION("beginning-of-defun", lisp_beginning_of_defun);
  REGISTER_NATIVE_ACTION("end-of-defun", lisp_end_of_defun);
  REGISTER_NATIVE_ACTION("describe-face", lisp_describe_face);
  REGISTER_NATIVE_ACTION("describe-variable", lisp_describe_variable);
  REGISTER_NATIVE_ACTION("exit-recursive-edit", lisp_exit_recursive_edit);
#undef REGISTER_NATIVE_ACTION
}

typedef struct DefaultKeyBinding {
  const char *notation;
  const char *command;
} DefaultKeyBinding;

static bool bind_default_command(const char *notation, const char *command) {
  if (!notation || !command || keychord_find_binding(&keymap, notation))
    return false;

  Lisp variable = lisp_c_lookup(command);
  if (!variable)
    return false;
  Lisp procedure = lisp_variable_ref(variable);
  if (!lisp_is_procedure(procedure)) {
    lisp_drop(&procedure);
    return false;
  }

  LispNativeCommandAction native = NULL;
  bool result;
  if (lisp_native_command_action(command, &native)) {
    char *description = get_scheme_proc_documentation(procedure);
    result = keychord_bind_native(&keymap, notation, native, procedure,
                                  description, PRESS | REPEAT);
    free(description);
  } else {
    result = lisp_keymap_bind_monad_value(notation, procedure);
  }
  lisp_drop(&procedure);
  return result;
}

static void bind_default_self_insert(int key, int mods) {
  const char *notation = key_to_notation(key, mods);
  if (notation)
    bind_default_command(notation, "self-insert-command");
}

/* The persistent image is now the owner of extension code, but a fresh
 * Glemax still needs a usable editor before an init.mon is present.  Install
 * the bootstrap keymap with the exact Monad procedure values exported by the
 * C editor primitives.  User/init.mon bindings win because existing entries
 * are never replaced here. */
void lisp_install_default_keybindings(void) {
  static const DefaultKeyBinding bindings[] = {
      {"C-b", "backward-char"},
      {"C-f", "forward-char"},
      {"C-n", "next-line"},
      {"C-p", "previous-line"},
      {"<left>", "backward-char"},
      {"<right>", "forward-char"},
      {"<down>", "next-line"},
      {"<up>", "previous-line"},
      {"M-f", "forward-word"},
      {"M-b", "backward-word"},
      {"C-<right>", "forward-word"},
      {"C-<left>", "backward-word"},
      {"M-d", "kill-word"},
      {"C-e", "end-of-line"},
      {"C-a", "beginning-of-line"},
      {"RET", "newline"},
      {"C-j", "newline"},
      {"C-m", "newline"},
      {"<backspace>", "delete-backward-char"},
      {"C-<backspace>", "backward-kill-word"},
      {"C-d", "delete-char"},
      {"<delete>", "delete-char"},
      {"C-o", "open-line"},
      {"C-M-o", "split-line"},
      {"C-SPC", "set-mark-command"},
      {"C-w", "kill-region"},
      {"M-w", "copy-region-as-kill"},
      {"C-y", "yank"},
      {"C-k", "kill-line"},
      {"C-x 2", "split-window-below"},
      {"C-x 3", "split-window-right"},
      {"C-x 0", "delete-window"},
      {"C-x 1", "delete-other-windows"},
      {"C-x o", "other-window"},
      {"C-x 5 2", "make-frame-command"},
      {"C-x 5 0", "delete-frame"},
      {"C-x 5 1", "delete-other-frames"},
      {"C-x 5 o", "other-frame"},
      {"C-x 5 b", "switch-to-buffer-other-frame"},
      {"C-x 5 f", "find-file-other-frame"},
      {"C-x 5 d", "dired-other-frame"},
      {"C-x 5 r", "find-file-read-only-other-frame"},
      {"C-x 5 C-o", "display-buffer-other-frame"},
      {"C-x +", "balance-windows"},
      {"C-x ^", "enlarge-window"},
      {"C-l", "recenter-top-bottom"},
      {"C-v", "scroll-up-command"},
      {"M-v", "scroll-down-command"},
      {"C-u", "universal-argument"},
      {"C--", "negative-argument"},
      {"M--", "negative-argument"},
      {"C-M--", "negative-argument"},
      {"M-x", "execute-extended-command"},
      {"M-:", "eval-expression"},
      {"C-g", "keyboard-quit"},
      {"C-x C-e", "eval-last-sexp"},
      {"C-h c", "describe-key-briefly"},
      {"C-h f", "describe-function"},
      {"C-h v", "describe-variable"},
      {"C-h C-f", "describe-face"},
      {"C-x C-b", "eval-buffer"},
      {"C-t", "transpose-chars"},
      {"M-t", "transpose-words"},
      {"M-u", "upcase-word"},
      {"M-l", "downcase-word"},
      {"M-c", "capitalize-word"},
      {"C-M-n", "forward-list"},
      {"C-M-p", "backward-list"},
      {"C-M-<down>", "down-list"},
      {"C-M-f", "forward-sexp"},
      {"C-M-b", "backward-sexp"},
      {"C-M-k", "kill-sexp"},
      {"C-M-SPC", "mark-sexp"},
      {"C-x C-s", "save-buffer"},
      {"C-x C-f", "find-file"},
      {"C-q", "quoted-insert"},
      {"C-/", "undo"},
      {"C-?", "undo-redo"},
      {"M-y", "yank-pop"},
      {"M-z", "zap-to-char"},
      {"M-SPC", "just-one-space"},
      {"M-\\", "delete-horizontal-space"},
      {"M-^", "delete-indentation"},
      {"C-x h", "mark-whole-buffer"},
      {"M-@", "mark-word"},
      {"M-h", "mark-paragraph"},
      {"C-x C-u", "upcase-region"},
      {"C-x C-l", "downcase-region"},
      {"M-q", "fill-paragraph"},
      {"M-;", "comment-dwim"},
      {"C-x C-;", "comment-line"},
      {"M-/", "dabbrev-expand"},
      {"M-%", "query-replace"},
      {"C-M-%", "query-replace-regexp"},
      {"C-x C-w", "write-file"},
      {"C-x i", "insert-file"},
      {"C-x s", "save-some-buffers"},
      {"M-g g", "goto-line"},
      {"M-g M-g", "goto-line"},
      {"M-g TAB", "move-to-column"},
      {"C-x =", "what-cursor-position"},
      {"M-=", "count-words-region"},
      {"C-S-<backspace>", "kill-whole-line"},
      {"C-x TAB", "indent-rigidly"},
      {"C-x x g", "revert-buffer"},
      {NULL, NULL}};

  for (size_t i = 0; bindings[i].notation; ++i)
    bind_default_command(bindings[i].notation, bindings[i].command);
  static const char *const digit_modifiers[] = {"C-", "M-", "C-M-"};
  for (size_t i = 0; i < 3; ++i)
    for (char digit = '0'; digit <= '9'; ++digit) {
      char notation[8];
      snprintf(notation, sizeof notation, "%s%c", digit_modifiers[i], digit);
      bind_default_command(notation, "digit-argument");
    }

  /* Character input arrives through GLFW's key callback.  Obsidian's text
   * callback is deliberately not the editor insertion path, because the
   * command loop must update this-command, prefix arguments, undo state,
   * and hooks before insertion. */
  bind_default_command("SPC", "self-insert-command");
  bind_default_command("TAB", "self-insert-command");
  for (int key = GLFW_KEY_A; key <= GLFW_KEY_Z; ++key) {
    bind_default_self_insert(key, 0);
    bind_default_self_insert(key, GLFW_MOD_SHIFT);
  }
  for (int key = GLFW_KEY_0; key <= GLFW_KEY_9; ++key) {
    bind_default_self_insert(key, 0);
    bind_default_self_insert(key, GLFW_MOD_SHIFT);
  }
  static const int punctuation[] = {
      GLFW_KEY_APOSTROPHE,    GLFW_KEY_COMMA,        GLFW_KEY_MINUS,
      GLFW_KEY_PERIOD,        GLFW_KEY_SLASH,        GLFW_KEY_SEMICOLON,
      GLFW_KEY_EQUAL,         GLFW_KEY_LEFT_BRACKET, GLFW_KEY_BACKSLASH,
      GLFW_KEY_RIGHT_BRACKET, GLFW_KEY_GRAVE_ACCENT};
  for (size_t i = 0; i < sizeof(punctuation) / sizeof(punctuation[0]); ++i) {
    bind_default_self_insert(punctuation[i], 0);
    bind_default_self_insert(punctuation[i], GLFW_MOD_SHIFT);
  }
}
