/* Searching and replacing, with Emacs regular expressions. */
#include "search.h"
#include "string_props.h"
#include "keystrokes.h"
#include "kmacro.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "edit.h"
#include "function_keys.h"
#include "marker.h"
#include "obsidian.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "regexp.h"
#include "rope.h"
#include "sexp.h"
#include "textprop.h"
#include <stdlib.h>
#include <string.h>
#include <wctype.h>

#define EDIT_FLAGS                                                             \
  (BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_CHECK_READ_ONLY |                     \
   BUFFER_EDIT_VISUAL_EVENT)

/// The text of a buffer

/* The current buffer in one piece, kept until it changes. */
static RegexpText buffer_text(void) {
  static char *text;
  static size_t length;
  static uint64_t generation, serial;
  static bool valid;
  if (!valid || generation != current_buffer->foreign_generation ||
      serial != current_buffer->edit_serial ||
      length != rope_byte_length(current_buffer->rope)) {
    free(text);
    text = rope_to_string(current_buffer->rope, &length);
    if (!text) {
      text = calloc(1, 1);
      length = 0;
    }
    generation = current_buffer->foreign_generation;
    serial = current_buffer->edit_serial;
    valid = true;
  }
  return (RegexpText){text, length,
                      rope_char_to_byte(current_buffer->rope,
                                        current_buffer->pt)};
}

static size_t position(const char *who, int argument, Lisp value) {
  size_t end = buffer_end(current_buffer);
  int64_t at = integer_or_marker(who, argument, value);
  size_t begin = buffer_begin(current_buffer);
  return at < (int64_t)begin ? begin : (size_t)at > end ? end : (size_t)at;
}

static bool given(Lisp value) {
  return value && !LISP_UNBOUND_P(value) && !lisp_nil_p(value);
}

static bool folds_case(void) { return lisp_get_bool("case-fold-search", true); }

static const Regexp *compiled(const char *who, Lisp pattern, bool literal,
                              bool fold) {
  if (!lisp_is_string(pattern))
    lisp_wrong_type_arg(who, 1, pattern);
  const char *text = lisp_c_string(pattern);
  if (!literal &&
      (strstr(text, "\\s") || strstr(text, "\\S") || strstr(text, "\\_"))) {
    char table[128];
    syntax_designators(current_buffer, table);
    regexp_set_syntax(table);
  }
  const char *error = NULL;
  const Regexp *regexp =
      regexp_compile(text, lisp_string_length(pattern), fold,
                     literal, &error);
  if (!regexp) {
    Lisp why = lisp_string(error);
    Lisp data = lisp_list_1(why);
    lisp_drop(&why);
    lisp_throw("invalid-regexp", data);
  }
  return regexp;
}

static bool found(RegexpResult result) {
  if (result == REGEXP_TOO_COMPLEX)
    lisp_errorf("search", "Stack overflow in regexp matcher");
  return result == REGEXP_FOUND;
}

/// Match data

/* Positions of the last match, in characters; -1 for a group without one. */
static struct MatchData {
  int64_t start[REGEXP_GROUPS], end[REGEXP_GROUPS];
  int count;
} last;

void *match_data_save(void) {
  struct MatchData *saved = malloc(sizeof(*saved));
  *saved = last;
  return saved;
}

void match_data_restore(void *saved) {
  last = *(struct MatchData *)saved;
  free(saved);
}

static void remember_buffer_match(const RegexpMatch *match) {
  const rope_t *rope = current_buffer->rope;
  last.count = match->count;
  for (int i = 0; i < match->count; i++) {
    bool set = match->start[i] != REGEXP_UNSET;
    last.start[i] =
        set ? (int64_t)rope_byte_to_char(rope, match->start[i]) : -1;
    last.end[i] = set ? (int64_t)rope_byte_to_char(rope, match->end[i]) : -1;
  }
}

static void remember_string_match(const RegexpMatch *match, const char *text) {
  last.count = match->count;
  for (int i = 0; i < match->count; i++) {
    bool set = match->start[i] != REGEXP_UNSET;
    last.start[i] =
        set ? (int64_t)lisp_string_characters(text, match->start[i]) : -1;
    last.end[i] =
        set ? (int64_t)lisp_string_characters(text, match->end[i]) : -1;
  }
}

static int group_number(const char *who, Lisp value) {
  if (!lisp_is_int(value))
    lisp_wrong_type_arg(who, 1, value);
  int64_t group = lisp_c_int(value);
  if (group < 0)
    lisp_out_of_range(who, value);
  return group < last.count ? (int)group : -1;
}

static Lisp match_edge(const char *who, Lisp value, const int64_t *edges) {
  int group = group_number(who, value);
  return group >= 0 && edges[group] >= 0 ? lisp_from_int(edges[group])
                                         : LISP_NIL;
}

static Lisp match_beginning(Lisp group) {
  return match_edge("match-beginning", group, last.start);
}

static Lisp match_end(Lisp group) {
  return match_edge("match-end", group, last.end);
}

static Lisp match_data(Lisp rest) {
  (void)rest;
  LispVec edges = {0};
  int count = last.count;
  while (count > 1 && last.start[count - 1] < 0)
    count--;
  for (int i = 0; i < count; i++) {
    bool set = last.start[i] >= 0;
    lisp_vec_push(&edges, set ? lisp_from_int(last.start[i]) : LISP_NIL);
    lisp_vec_push(&edges, set ? lisp_from_int(last.end[i]) : LISP_NIL);
  }
  Lisp list = lisp_vec_to_list(&edges);
  lisp_vec_free(&edges);
  return list;
}

static Lisp set_match_data(Lisp list, Lisp reseat) {
  (void)reseat;
  last.count = 0;
  while (lisp_is_cons(list) && last.count < REGEXP_GROUPS) {
    Lisp start = lisp_car_borrowed(list), end = NULL;
    list = lisp_cdr_borrowed(list);
    if (lisp_is_cons(list)) {
      end = lisp_car_borrowed(list);
      list = lisp_cdr_borrowed(list);
    }
    bool set = given(start) && given(end);
    last.start[last.count] =
        set ? (int64_t)position("set-match-data", 1, start) : -1;
    last.end[last.count++] =
        set ? (int64_t)position("set-match-data", 1, end) : -1;
  }
  return LISP_NIL;
}

static Lisp buffer_piece(size_t start, size_t end) {
  size_t from = rope_char_to_byte(current_buffer->rope, start);
  size_t bytes = rope_char_to_byte(current_buffer->rope, end) - from;
  char *text = malloc(bytes + 1);
  rope_copy_bytes(current_buffer->rope, from, bytes, text, bytes + 1);
  Lisp piece = lisp_string_n(text, bytes);
  free(text);
  return piece;
}

static Lisp match_string(Lisp group_value, Lisp string) {
  int group = group_number("match-string", group_value);
  if (group < 0 || last.start[group] < 0)
    return LISP_NIL;
  if (!given(string)) {
    size_t end = buffer_end(current_buffer);
    if ((size_t)last.end[group] > end)
      lisp_out_of_range("match-string", group_value);
    return buffer_piece((size_t)last.start[group], (size_t)last.end[group]);
  }
  const char *text = lisp_c_string(string);
  size_t length = lisp_string_length(string);
  size_t from = lisp_string_byte_offset(text, length, (size_t)last.start[group]);
  size_t to = lisp_string_byte_offset(text, length, (size_t)last.end[group]);
  return lisp_string_n(text + from, to - from);
}

/// Searching

typedef struct {
  const char *who;
  bool backward, literal;
} Search;

static Lisp search(const Search *kind, Lisp pattern, Lisp bound, Lisp noerror,
                   Lisp count_value) {
  const Regexp *regexp =
      compiled(kind->who, pattern, kind->literal, folds_case());
  int64_t count = given(count_value) ? lisp_c_int(count_value) : 1;
  bool backward = kind->backward;
  if (count < 0) {
    backward = !backward;
    count = -count;
  }
  size_t limit = given(bound) ? position(kind->who, 2, bound)
                 : backward   ? buffer_begin(current_buffer)
                              : buffer_end(current_buffer);
  if (backward ? limit > current_buffer->pt : limit < current_buffer->pt)
    lisp_errorf(kind->who, "Invalid search bound (wrong side of point)");
  RegexpText text = buffer_text();
  size_t stop = rope_char_to_byte(current_buffer->rope, limit);
  size_t at = text.point;
  RegexpMatch match;
  for (; count > 0; count--) {
    if (!found(regexp_search(regexp, &text, at, stop, backward, &match))) {
      if (!given(noerror)) {
        Lisp data = lisp_list_1(pattern);
        lisp_throw("search-failed", data);
      }
      if (!lisp_is_eq(noerror, LISP_T))
        set_point(limit);
      return LISP_NIL;
    }
    at = backward ? match.start[0] : match.end[0];
  }
  if (at != text.point || match.count)
    remember_buffer_match(&match);
  set_point(rope_byte_to_char(current_buffer->rope, at));
  update_goal_column();
  return lisp_from_int((int64_t)current_buffer->pt);
}

#define DEFINE_SEARCH(function, name, backward, literal)                       \
  static Lisp function(Lisp pattern, Lisp bound, Lisp noerror, Lisp count) {   \
    return search(&(Search){name, backward, literal}, pattern, bound, noerror, \
                  count);                                                      \
  }
DEFINE_SEARCH(search_forward, "search-forward", false, true)
DEFINE_SEARCH(search_backward, "search-backward", true, true)
DEFINE_SEARCH(re_search_forward, "re-search-forward", false, false)
DEFINE_SEARCH(re_search_backward, "re-search-backward", true, false)

static Lisp match_at_point(Lisp pattern, bool remember) {
  const Regexp *regexp = compiled("looking-at", pattern, false, folds_case());
  RegexpText text = buffer_text();
  RegexpMatch match;
  if (!found(regexp_match(regexp, &text, text.point, text.length, &match)))
    return LISP_NIL;
  if (remember)
    remember_buffer_match(&match);
  return LISP_T;
}

static Lisp looking_at(Lisp pattern, Lisp inhibit) {
  return match_at_point(pattern, !given(inhibit));
}

static Lisp looking_at_p(Lisp pattern) {
  return match_at_point(pattern, false);
}

static Lisp looking_back(Lisp pattern, Lisp limit, Lisp greedy) {
  (void)greedy;
  const Regexp *regexp = compiled("looking-back", pattern, false, folds_case());
  RegexpText text = buffer_text();
  size_t least = given(limit) ? rope_char_to_byte(current_buffer->rope,
                                                  position("looking-back", 2,
                                                           limit))
                              : 0;
  for (size_t at = text.point;; at--) {
    RegexpMatch match;
    bool starts = at == text.length || (text.text[at] & 0xC0) != 0x80;
    if (starts &&
        found(regexp_match(regexp, &text, at, text.point, &match)) &&
        match.end[0] == text.point) {
      remember_buffer_match(&match);
      return LISP_T;
    }
    if (at <= least)
      return LISP_NIL;
  }
}

static Lisp match_string_from(const char *who, Lisp pattern, Lisp string,
                              Lisp start, bool remember) {
  const Regexp *regexp = compiled(who, pattern, false, folds_case());
  if (!lisp_is_string(string))
    lisp_wrong_type_arg(who, 2, string);
  RegexpText text = {lisp_c_string(string), lisp_string_length(string),
                     REGEXP_UNSET};
  size_t from = 0;
  if (given(start)) {
    int64_t at = lisp_c_int(start);
    int64_t length = (int64_t)lisp_string_characters(text.text, text.length);
    if (at < 0)
      at += length;
    if (at < 0 || at > length)
      lisp_out_of_range(who, start);
    from = lisp_string_byte_offset(text.text, text.length, (size_t)at);
  }
  RegexpMatch match;
  if (!found(regexp_search(regexp, &text, from, text.length, false, &match)))
    return LISP_NIL;
  if (remember)
    remember_string_match(&match, text.text);
  return lisp_from_int(
      (int64_t)lisp_string_characters(text.text, match.start[0]));
}

static Lisp string_match(Lisp pattern, Lisp string, Lisp start, Lisp inhibit) {
  return match_string_from("string-match", pattern, string, start,
                           !given(inhibit));
}

static Lisp string_match_p(Lisp pattern, Lisp string, Lisp start) {
  return match_string_from("string-match-p", pattern, string, start, false);
}

/// Splitting

/* Move FROM and TO past what TRIM matches at the ends of the text there. */
static void trim_ends(const Regexp *trim, const RegexpText *text, size_t *from,
                      size_t *to) {
  RegexpMatch match;
  if (found(regexp_match(trim, text, *from, *to, &match)))
    *from = match.end[0];
  for (size_t at = *from; at < *to; at++)
    if ((text->text[at] & 0xC0) != 0x80 &&
        found(regexp_match(trim, text, at, *to, &match)) &&
        match.end[0] == *to) {
      *to = at;
      return;
    }
}

static Lisp split_string(Lisp string, Lisp separators, Lisp omit_nulls,
                         Lisp trim) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("split-string", 1, string);
  bool keep = given(separators) && !given(omit_nulls);
  const Regexp *ends =
      given(trim) ? compiled("split-string", trim, false, folds_case()) : NULL;
  Lisp space = given(separators) ? lisp_own(separators)
                                 : lisp_string("[ \f\t\n\r\v]+");
  const Regexp *between = compiled("split-string", space, false, folds_case());
  lisp_drop(&space);
  RegexpText text = {lisp_c_string(string), lisp_string_length(string),
                     REGEXP_UNSET};
  LispVec parts = {0};
  RegexpMatch match = {0};
  size_t start = 0;
  for (bool any = false, more = true; more; any = true) {
    size_t from = start;
    /* After an empty match, one character further */
    if (any && start == match.start[0] && start < text.length)
      do
        from++;
      while (from < text.length && (text.text[from] & 0xC0) == 0x80);
    more = start < text.length &&
           found(regexp_search(between, &text, from, text.length, false,
                               &match));
    size_t begin = start, end = more ? match.start[0] : text.length;
    if (ends)
      trim_ends(ends, &text, &begin, &end);
    if (keep || begin < end) {
      Lisp part = lisp_string_n(text.text + begin, end - begin);
      if (begin < end && string_props_any(string)) {
        size_t first = lisp_string_characters(text.text, begin);
        size_t count = lisp_string_characters(text.text + begin, end - begin);
        string_props_copy(string, first, first + count, part, 0);
      }
      lisp_vec_push(&parts, part);
    }
    if (more)
      start = match.end[0];
  }
  Lisp list = lisp_vec_to_list(&parts);
  lisp_vec_free(&parts);
  return list;
}

/// Replacing

typedef struct {
  char *text;
  size_t length, capacity;
} Text;

static void put(Text *out, const char *bytes, size_t length) {
  if (out->length + length + 1 > out->capacity) {
    out->capacity = (out->length + length + 1) * 2;
    out->text = realloc(out->text, out->capacity);
  }
  memcpy(out->text + out->length, bytes, length);
  out->length += length;
  out->text[out->length] = '\0';
}

/* Change the case of BYTES the way the text it replaces, OLD, is written:
 * all capitals, or each word with one. */
static void put_with_case_of(Text *out, const char *bytes, size_t length,
                             const char *old, size_t old_length) {
  bool lower = false, upper_word = false, all_capitalized = true;
  bool several = false, in_word = false, any = false;
  for (size_t at = 0; at < old_length;) {
    size_t width;
    uint32_t c = utf8_decode(old + at, old_length - at, &width);
    at += width ? width : 1;
    bool word = isWordChar(c);
    if (iswlower((wint_t)c)) {
      lower = true;
      if (!in_word)
        all_capitalized = false;
    } else if (iswupper((wint_t)c)) {
      any = true;
      if (in_word)
        several = true;
      else
        upper_word = true;
    } else if (word && !in_word)
      all_capitalized = false;
    in_word = word;
  }
  bool upcase = any && !lower && several;
  bool capitalize = !upcase && any && upper_word && all_capitalized;
  if (any && !lower && !several)
    capitalize = true; /* One letter alone says that much */
  in_word = false;
  for (size_t at = 0; at < length;) {
    size_t width;
    uint32_t c = utf8_decode(bytes + at, length - at, &width);
    at += width ? width : 1;
    if (upcase || (capitalize && !in_word))
      c = (uint32_t)towupper((wint_t)c);
    in_word = isWordChar(c);
    char encoded[8];
    put(out, encoded, utf8_encode(c, encoded));
  }
}

/* What TEMPLATE stands for after MATCH in TEXT. */
static Text replacement(const char *template, size_t length, bool literal,
                        bool fixed_case, const char *text,
                        const RegexpMatch *match) {
  Text plain = {0}, cased = {0};
  put(&plain, "", 0);
  for (size_t i = 0; i < length; i++) {
    if (literal || template[i] != '\\') {
      put(&plain, template + i, 1);
      continue;
    }
    char c = ++i < length ? template[i] : '\0';
    int group = c == '&' ? 0 : c >= '0' && c <= '9' ? c - '0' : -1;
    if (group >= 0) {
      if (group < match->count && match->start[group] != REGEXP_UNSET)
        put(&plain, text + match->start[group],
            match->end[group] - match->start[group]);
    } else if (c == '\\')
      put(&plain, "\\", 1);
    else if (c != '?') {
      free(plain.text);
      lisp_errorf("replace-match", "Invalid use of `\\' in replacement text");
    } else
      put(&plain, "\\?", 2);
  }
  if (fixed_case)
    return plain;
  put(&cased, "", 0);
  put_with_case_of(&cased, plain.text, plain.length, text + match->start[0],
                   match->end[0] - match->start[0]);
  free(plain.text);
  return cased;
}

static bool replace_in_buffer(size_t start, size_t end, const Text *text,
                              size_t *inserted) {
  return buffer_edit_replace(current_buffer, start, end - start, text->text,
                             text->length, EDIT_FLAGS, NULL, inserted);
}

static Lisp replace_match(Lisp new_text, Lisp fixed_case, Lisp literal,
                          Lisp string, Lisp subexpression) {
  if (!lisp_is_string(new_text))
    lisp_wrong_type_arg("replace-match", 1, new_text);
  int group = given(subexpression)
                  ? group_number("replace-match", subexpression)
                  : 0;
  if (group < 0 || !last.count || last.start[group] < 0)
    lisp_errorf("replace-match", "replace-match subexpression does not exist");
  RegexpText text = given(string)
                        ? (RegexpText){lisp_c_string(string),
                                       lisp_string_length(string), 0}
                        : buffer_text();
  size_t length = given(string)
                      ? lisp_string_characters(text.text, text.length)
                      : buffer_end(current_buffer);
  RegexpMatch match = {.count = last.count};
  for (int i = 0; i < last.count; i++) {
    bool set = last.start[i] >= 0;
    if (set && ((size_t)last.end[i] > length || last.end[i] < last.start[i]))
      lisp_out_of_range("replace-match", new_text);
    match.start[i] = match.end[i] = REGEXP_UNSET;
    if (set && given(string)) {
      match.start[i] = lisp_string_byte_offset(text.text, text.length,
                                               (size_t)last.start[i]);
      match.end[i] = lisp_string_byte_offset(text.text, text.length,
                                             (size_t)last.end[i]);
    } else if (set) {
      match.start[i] =
          rope_char_to_byte(current_buffer->rope, (size_t)last.start[i]);
      match.end[i] =
          rope_char_to_byte(current_buffer->rope, (size_t)last.end[i]);
    }
  }
  size_t start = match.start[group], end = match.end[group];
  RegexpMatch cased = match;
  cased.start[0] = match.start[0];
  Text new = replacement(lisp_c_string(new_text), lisp_string_length(new_text),
                         given(literal), given(fixed_case), text.text, &cased);
  if (given(string)) {
    Text whole = {0};
    put(&whole, text.text, start);
    put(&whole, new.text, new.length);
    put(&whole, text.text + end, text.length - end);
    Lisp result = lisp_string_n(whole.text, whole.length);
    free(whole.text);
    free(new.text);
    return result;
  }
  size_t inserted = 0;
  size_t from = (size_t)last.start[group], to = (size_t)last.end[group];
  bool changed = replace_in_buffer(from, to, &new, &inserted);
  free(new.text);
  if (!changed && from != to)
    lisp_throw("buffer-read-only", LISP_NIL);
  int64_t shift = (int64_t)inserted - (int64_t)(to - from);
  for (int i = 0; i < last.count; i++) {
    if (last.start[i] >= (int64_t)to && i != group)
      last.start[i] += shift;
    if (last.end[i] >= (int64_t)to)
      last.end[i] += shift;
  }
  set_point(from + inserted);
  return LISP_NIL;
}

/* Where a part of a new string comes from, for its text properties. */
typedef struct {
  Lisp from; // Owned
  size_t start, end, at;
} Part;

typedef struct {
  Part *parts;
  size_t count, capacity;
} Parts;

/* What is at the end of OUT will be from START to END in FROM, in bytes. */
static void note_part(Parts *parts, Lisp from, size_t start, size_t end,
                      const Text *out) {
  if (start == end || !string_props_any(from))
    return;
  if (parts->count == parts->capacity) {
    parts->capacity = parts->capacity ? parts->capacity * 2 : 8;
    parts->parts = realloc(parts->parts, parts->capacity * sizeof(Part));
    if (!parts->parts)
      abort();
  }
  const char *text = lisp_c_string(from);
  parts->parts[parts->count++] =
      (Part){lisp_own(from), lisp_string_characters(text, start),
             lisp_string_characters(text, end),
             lisp_string_characters(out->text, out->length)};
}

static Lisp replace_regexp_in_string(Lisp arguments) {
  Lisp argument[7] = {0};
  int count = 0;
  for (Lisp at = arguments; lisp_is_cons(at) && count < 7;
       at = lisp_cdr_borrowed(at))
    argument[count++] = lisp_car_borrowed(at);
  if (count < 3)
    lisp_errorf("replace-regexp-in-string", "Wrong number of arguments");
  Lisp pattern = argument[0], new_text = argument[1], string = argument[2];
  bool computed = lisp_is_procedure(new_text) || lisp_is_symbol(new_text);
  if (!computed && !lisp_is_string(new_text))
    lisp_wrong_type_arg("replace-regexp-in-string", 2, new_text);
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("replace-regexp-in-string", 3, string);
  RegexpText text = {lisp_c_string(string), lisp_string_length(string),
                     REGEXP_UNSET};
  size_t at = given(argument[6])
                  ? lisp_string_byte_offset(text.text, text.length,
                                            (size_t)lisp_c_int(argument[6]))
                  : 0;
  Text out = {0};
  Parts parts = {0};
  put(&out, "", 0);
  while (at < text.length) {
    RegexpMatch match;
    /* The function may have searched for something else. */
    const Regexp *regexp =
        compiled("replace-regexp-in-string", pattern, false, folds_case());
    if (!found(regexp_search(regexp, &text, at, text.length, false, &match)))
      break;
    size_t start = match.start[0], end = match.end[0];
    if (start == end) { /* Like Emacs, take a character along */
      if (start >= text.length)
        break;
      do
        end++;
      while (end < text.length && (text.text[end] & 0xC0) == 0x80);
    }
    note_part(&parts, string, at, start, &out);
    put(&out, text.text + at, start - at);
    char *template = NULL;
    size_t length = 0;
    if (computed) {
      remember_string_match(&match, text.text);
      Lisp function = lisp_called_function("replace-regexp-in-string", new_text);
      Lisp matched =
          lisp_string_n(text.text + start, match.end[0] - match.start[0]);
      Lisp made = lisp_call_1(function, matched);
      if (!lisp_is_string(made)) {
        free(out.text);
        lisp_wrong_type_arg("replace-regexp-in-string", 2, made);
      }
      length = lisp_string_length(made);
      template = strndup(lisp_c_string(made), length);
      if (!memchr(template, '\\', length) || given(argument[4]))
        note_part(&parts, made, 0, length, &out);
      lisp_drop(&made);
      lisp_drop(&matched);
      lisp_drop(&function);
    }
    Text new = replacement(template ? template : lisp_c_string(new_text),
                           template ? length : lisp_string_length(new_text),
                           given(argument[4]), given(argument[3]), text.text,
                           &match);
    put(&out, new.text, new.length);
    if (match.start[0] == match.end[0])
      put(&out, text.text + start, end - start);
    free(new.text);
    free(template);
    at = end;
  }
  note_part(&parts, string, at, text.length, &out);
  put(&out, text.text + at, text.length - at);
  Lisp result = lisp_string_n(out.text, out.length);
  free(out.text);
  for (size_t i = 0; i < parts.count; i++) {
    Part *part = &parts.parts[i];
    string_props_copy(part->from, part->start, part->end, result, part->at);
    lisp_drop(&part->from);
  }
  free(parts.parts);
  return result;
}

/// Replacement commands

/* Letters in the pattern, other than in an escape, make case matter. */
static bool has_uppercase(Lisp pattern, bool regexp) {
  const char *text = lisp_c_string(pattern);
  size_t length = lisp_string_length(pattern);
  for (size_t at = 0; at < length;) {
    size_t width;
    uint32_t c = utf8_decode(text + at, length - at, &width);
    at += width ? width : 1;
    if (regexp && c == '\\')
      at++;
    else if (iswupper((wint_t)c))
      return true;
  }
  return false;
}

typedef struct {
  Lisp from, to;
  bool regexp, delimited;
  size_t at, end; /* Characters; END moves with the changes */
  bool fold, fixed_case;
  int replaced;
} Replacing;

static Replacing replacing(const char *who, Lisp from, Lisp to, Lisp delimited,
                           Lisp start, Lisp end, bool regexp) {
  if (!lisp_is_string(from) || !lisp_is_string(to))
    lisp_wrong_type_arg(who, lisp_is_string(from) ? 2 : 1,
                        lisp_is_string(from) ? to : from);
  Replacing r = {.from = from, .to = to, .regexp = regexp,
                 .delimited = given(delimited),
                 .at = current_buffer->pt,
                 .end = buffer_end(current_buffer)};
  if (given(start) && given(end)) {
    r.at = position(who, 4, start);
    r.end = position(who, 5, end);
    if (r.at > r.end) {
      size_t other = r.at;
      r.at = r.end;
      r.end = other;
    }
  } else if (current_buffer->region.active && current_buffer->region.mark >= 0)
    region_bounds(&r.at, &r.end);
  r.fold = folds_case() && !has_uppercase(from, regexp);
  r.fixed_case =
      !r.fold || !lisp_get_bool("case-replace", true) ||
      has_uppercase(to, regexp);
  return r;
}

static bool delimited_match(const RegexpText *text, const RegexpMatch *match) {
  const char *error;
  const Regexp *boundary = regexp_compile("\\b", 2, false, false, &error);
  RegexpMatch ignored;
  return regexp_match(boundary, text, match->start[0], text->length,
                      &ignored) == REGEXP_FOUND &&
         regexp_match(boundary, text, match->end[0], text->length, &ignored) ==
             REGEXP_FOUND;
}

/* The next match, in characters in START and END, and its replacement. */
static bool next_replacement(Replacing *r, size_t *start, size_t *end,
                             Text *new) {
  if (r->at > r->end)
    return false;
  const Regexp *regexp = compiled("replace", r->from, !r->regexp, r->fold);
  RegexpText text = buffer_text();
  const rope_t *rope = current_buffer->rope;
  size_t at = rope_char_to_byte(rope, r->at);
  size_t stop = rope_char_to_byte(rope, r->end);
  RegexpMatch match;
  while (found(regexp_search(regexp, &text, at, stop, false, &match))) {
    if (r->delimited && !delimited_match(&text, &match)) {
      at = match.end[0] > match.start[0] ? match.end[0] : match.end[0] + 1;
      if (at > stop)
        return false;
      continue;
    }
    *start = rope_byte_to_char(rope, match.start[0]);
    *end = rope_byte_to_char(rope, match.end[0]);
    *new = replacement(lisp_c_string(r->to), lisp_string_length(r->to),
                       !r->regexp, r->fixed_case, text.text, &match);
    return true;
  }
  return false;
}

/* Go on after a match [START, END) that is now LENGTH characters long. */
static void pass_replacement(Replacing *r, size_t start, size_t end,
                             size_t length) {
  r->end = r->end + length - (end - start);
  r->at = start + length + (start == end ? 1 : 0);
}

/* Replace all the rest, copying the text just once. */
static bool replace_all(Replacing *r) {
  const Regexp *regexp = compiled("replace", r->from, !r->regexp, r->fold);
  RegexpText text = buffer_text();
  const rope_t *rope = current_buffer->rope;
  size_t begin = rope_char_to_byte(rope, r->at < r->end ? r->at : r->end);
  size_t stop = rope_char_to_byte(rope, r->end);
  struct Change {
    size_t start, end; /* Characters */
    Text new;
  } *changes = NULL;
  size_t count = 0, capacity = 0;
  for (size_t at = begin; at <= stop;) {
    RegexpMatch match;
    if (!found(regexp_search(regexp, &text, at, stop, false, &match)))
      break;
    size_t start = match.start[0], end = match.end[0];
    at = end > start ? end : end + 1;
    while (at < stop && (text.text[at] & 0xC0) == 0x80)
      at++;
    if (r->delimited && !delimited_match(&text, &match))
      continue;
    if (count == capacity) {
      capacity = capacity ? capacity * 2 : 64;
      changes = realloc(changes, capacity * sizeof(*changes));
    }
    changes[count++] = (struct Change){
        rope_byte_to_char(rope, start), rope_byte_to_char(rope, end),
        replacement(lisp_c_string(r->to), lisp_string_length(r->to), !r->regexp,
                    r->fixed_case, text.text, &match)};
  }
  /* From the end, so that the positions before stay right. */
  bool changed = true;
  size_t shift = 0, last_end = r->at, removed = 0;
  buffer_edit_transaction_begin(current_buffer);
  for (size_t i = count; i-- > 0;) {
    size_t inserted = 0;
    if (changed && (changes[i].end > changes[i].start || changes[i].new.length))
      changed = replace_in_buffer(changes[i].start, changes[i].end,
                                  &changes[i].new, &inserted);
    if (i == count - 1)
      last_end = changes[i].end;
    shift += inserted;
    removed += changes[i].end - changes[i].start;
    free(changes[i].new.text);
  }
  buffer_edit_transaction_end(current_buffer);
  free(changes);
  if (count && changed) {
    r->replaced += (int)count;
    set_point(last_end + shift - removed);
  }
  return changed;
}

static void report_replaced(const Replacing *r) {
  message("Replaced %d occurrence%s", r->replaced, r->replaced == 1 ? "" : "s");
}

static Lisp replace_command(const char *who, Lisp from, Lisp to, Lisp delimited,
                            Lisp start, Lisp end, bool regexp) {
  Replacing r = replacing(who, from, to, delimited, start, end, regexp);
  if (!replace_all(&r))
    return LISP_NIL; /* It said why */
  report_replaced(&r);
  return LISP_NIL;
}

static Lisp replace_string(Lisp from, Lisp to, Lisp delimited, Lisp start,
                           Lisp end) {
  return replace_command("replace-string", from, to, delimited, start, end,
                         false);
}

static Lisp replace_regexp(Lisp from, Lisp to, Lisp delimited, Lisp start,
                           Lisp end) {
  return replace_command("replace-regexp", from, to, delimited, start, end,
                         true);
}

/// Asking about each one

static bool reading_key;
static char key_read[64];

static bool key_interceptor(int key, int action, int modifiers) {
  if (!reading_key)
    return false;
  if (action != PRESS && action != REPEAT)
    return true;
  if (key >= KEY_LEFT_SHIFT && key <= KEY_RIGHT_SUPER)
    return true;
  const char *notation = key_to_notation(key, modifiers);
  snprintf(key_read, sizeof(key_read), "%s", notation ? notation : "");
  reading_key = false;
  exit_recursive_edit();
  return true;
}

const char *read_key(void) {
  extern bool batch_mode;
  if (batch_mode && !kmacro_executing())
    return "C-g";
  strcpy(key_read, "C-g");
  forget_pending_keys(); /* The sequence that ran this command is complete. */
  reading_key = true;
  recursive_edit();
  reading_key = false;
  return key_read;
}

static bool one_of(const char *key, const char *const *keys) {
  for (; *keys; keys++)
    if (strcmp(key, *keys) == 0)
      return true;
  return false;
}

static void show_match(size_t start, size_t end, bool shown) {
  Lisp face = lisp_from_locale_symbol("isearch");
  if (shown)
    textprop_add_face(current_buffer, start, end, face);
  else
    textprop_remove_face(current_buffer, start, end, face);
  lisp_drop(&face);
}

static Lisp query(const char *who, Lisp from, Lisp to, Lisp delimited,
                  Lisp start_value, Lisp end_value, bool regexp) {
  static const char *const act[] = {"y", "SPC", "Y", NULL};
  static const char *const skip[] = {"n", "<delete>", "<backspace>", "N", "DEL",
                                     NULL};
  static const char *const quit[] = {"q", "RET", "<return>", "C-g", "ESC",
                                     "<escape>", NULL};
  Replacing r =
      replacing(who, from, to, delimited, start_value, end_value, regexp);
  Buffer *buffer = current_buffer;
  bool cancelled = false;
  size_t start, end;
  Text new = {0};
  deactivate_mark();
  while (next_replacement(&r, &start, &end, &new)) {
    set_point(end);
    show_match(start, end, true);
    message("Query replacing %s%s with %s: (y, n, !, ., or q)",
            regexp ? "regexp " : "", lisp_c_string(from), lisp_c_string(to));
    const char *key = read_key();
    if (current_buffer != buffer) {
      free(new.text);
      return LISP_NIL;
    }
    show_match(start, end, false);
    bool last_one = strcmp(key, ".") == 0;
    size_t length = end - start;
    if (one_of(key, act) || last_one) {
      if (!replace_in_buffer(start, end, &new, &length)) {
        free(new.text);
        return LISP_NIL;
      }
      r.replaced++;
      set_point(start + length);
      pass_replacement(&r, start, end, length);
    } else if (one_of(key, skip))
      pass_replacement(&r, start, end, length);
    else if (strcmp(key, "!") == 0) {
      free(new.text);
      new.text = NULL;
      r.at = start;
      if (!replace_all(&r))
        return LISP_NIL;
      break;
    } else {
      cancelled = strcmp(key, "C-g") == 0;
      if (!one_of(key, quit))
        message("Unknown answer: %s", key);
      free(new.text);
      new.text = NULL;
      if (!one_of(key, quit))
        continue;
      break;
    }
    free(new.text);
    new.text = NULL;
    if (last_one)
      break;
  }
  free(new.text);
  if (cancelled)
    message("Quit");
  else
    report_replaced(&r);
  return LISP_NIL;
}

static Lisp query_replace(Lisp from, Lisp to, Lisp delimited, Lisp start,
                          Lisp end) {
  return query("query-replace", from, to, delimited, start, end, false);
}

static Lisp query_replace_regexp(Lisp from, Lisp to, Lisp delimited, Lisp start,
                                 Lisp end) {
  return query("query-replace-regexp", from, to, delimited, start, end, true);
}

/// Lines that match

typedef enum { COUNT, KEEP, FLUSH } LineAction;

static Lisp matching_lines(const char *who, Lisp pattern, Lisp start_value,
                           Lisp end_value, LineAction action) {
  Lisp none = lisp_string("");
  Replacing r = replacing(who, pattern, none, NULL, start_value, end_value,
                          true);
  lisp_drop(&none);
  const Regexp *regexp = compiled(who, pattern, false, r.fold);
  RegexpText text = buffer_text();
  const rope_t *rope = current_buffer->rope;
  size_t at = rope_char_to_byte(rope, r.at);
  size_t stop = rope_char_to_byte(rope, r.end);
  RegexpMatch match;
  int count = 0;
  if (action == COUNT) {
    while (at <= stop &&
           found(regexp_search(regexp, &text, at, stop, false, &match))) {
      count++;
      at = match.end[0] > match.start[0] ? match.end[0] : match.end[0] + 1;
    }
    message("%d occurrence%s", count, count == 1 ? "" : "s");
    return lisp_from_int(count);
  }
  if (at > 0 && text.text[at - 1] != '\n') { /* Whole lines only */
    const char *next = memchr(text.text + at, '\n', text.length - at);
    if (action == KEEP)
      at = next ? (size_t)(next - text.text) + 1 : text.length;
    else
      while (at > 0 && text.text[at - 1] != '\n')
        at--;
  }
  Text kept = {0};
  put(&kept, "", 0);
  size_t begin = at;
  while (at < stop) {
    const char *newline = memchr(text.text + at, '\n', text.length - at);
    size_t next = newline ? (size_t)(newline - text.text) + 1 : text.length;
    size_t limit = newline ? next - 1 : next;
    bool matches =
        found(regexp_search(regexp, &text, at, limit, false, &match));
    if (matches == (action == KEEP))
      put(&kept, text.text + at, next - at);
    else
      count++;
    at = next;
  }
  if (count) {
    size_t from = rope_byte_to_char(rope, begin);
    size_t to = rope_byte_to_char(rope, at), inserted = 0;
    replace_in_buffer(from, to, &kept, &inserted);
    set_point(from);
  }
  free(kept.text);
  if (action == FLUSH)
    message("Deleted %d matching line%s", count, count == 1 ? "" : "s");
  return action == FLUSH ? lisp_from_int(count) : LISP_NIL;
}

static Lisp how_many(Lisp pattern, Lisp start, Lisp end) {
  return matching_lines("how-many", pattern, start, end, COUNT);
}

static Lisp keep_lines(Lisp pattern, Lisp start, Lisp end) {
  return matching_lines("keep-lines", pattern, start, end, KEEP);
}

static Lisp flush_lines(Lisp pattern, Lisp start, Lisp end) {
  return matching_lines("flush-lines", pattern, start, end, FLUSH);
}

/// Bindings

void init_search_bindings(void) {
  static const struct {
    const char *name;
    int required, optional;
    Lisp (*function)();
    const char *interactive, *documentation;
  } functions[] = {
      {"match-beginning", 1, 0, (Lisp(*)())match_beginning, NULL, NULL},
      {"match-end", 1, 0, (Lisp(*)())match_end, NULL, NULL},
      {"set-match-data", 1, 1, (Lisp(*)())set_match_data, NULL, NULL},
      {"match-string", 1, 1, (Lisp(*)())match_string, NULL, NULL},
      {"match-string-no-properties", 1, 1, (Lisp(*)())match_string, NULL, NULL},
      {"looking-at", 1, 1, (Lisp(*)())looking_at, NULL, NULL},
      {"looking-at-p", 1, 0, (Lisp(*)())looking_at_p, NULL, NULL},
      {"looking-back", 1, 2, (Lisp(*)())looking_back, NULL, NULL},
      {"string-match", 2, 2, (Lisp(*)())string_match, NULL, NULL},
      {"string-match-p", 2, 1, (Lisp(*)())string_match_p, NULL, NULL},
      {"split-string", 1, 3, (Lisp(*)())split_string, NULL,
       "Split STRING into substrings bounded by matches for SEPARATORS.\n"
       "SEPARATORS defaults to white space, and then OMIT-NULLS is implied.\n"
       "With TRIM, what that matches at the ends of each is left out."},
      {"replace-match", 1, 4, (Lisp(*)())replace_match, NULL, NULL},
      {"search-forward", 1, 3, (Lisp(*)())search_forward, "sSearch: ",
       "Search forward from point for STRING.\nSet point to the end of the "
       "occurrence found, and return point."},
      {"search-backward", 1, 3, (Lisp(*)())search_backward,
       "sSearch backward: ",
       "Search backward from point for STRING.\nSet point to the beginning of "
       "the occurrence found, and return point."},
      {"re-search-forward", 1, 3, (Lisp(*)())re_search_forward, "sRE search: ",
       "Search forward from point for regular expression REGEXP.\nSet point to "
       "the end of the occurrence found, and return point."},
      {"re-search-backward", 1, 3, (Lisp(*)())re_search_backward,
       "sRE search backward: ",
       "Search backward from point for regular expression REGEXP.\nSet point "
       "to the beginning of the occurrence found, and return point."},
      {"replace-string", 2, 3, (Lisp(*)())replace_string,
       "sReplace string: \nsWith: ",
       "Replace occurrences of FROM-STRING with TO-STRING from point on, or in "
       "the region if it is active."},
      {"replace-regexp", 2, 3, (Lisp(*)())replace_regexp,
       "sReplace regexp: \nsWith: ",
       "Replace things after point matching REGEXP with TO-STRING.\nIn "
       "TO-STRING, `\\&' stands for whatever matched, and `\\N' for its group "
       "N."},
      {"query-replace", 2, 3, (Lisp(*)())query_replace,
       "sQuery replace: \nsWith: ",
       "Replace some occurrences of FROM-STRING with TO-STRING, asking about "
       "each.\n\nType y or SPC to replace it, n or DEL to skip it, ! to "
       "replace all the rest,\n. to replace this one and stop, and q or RET to "
       "stop."},
      {"query-replace-regexp", 2, 3, (Lisp(*)())query_replace_regexp,
       "sQuery replace regexp: \nsWith: ",
       "Replace some things after point matching REGEXP with TO-STRING, asking "
       "about each."},
      {"how-many", 1, 2, (Lisp(*)())how_many, "sHow many matches for regexp: ",
       "Print and return the number of matches for REGEXP following point."},
      {"count-matches", 1, 2, (Lisp(*)())how_many,
       "sHow many matches for regexp: ",
       "Print and return the number of matches for REGEXP following point."},
      {"keep-lines", 1, 2, (Lisp(*)())keep_lines,
       "sKeep lines containing match for regexp: ",
       "Delete all lines except those containing matches for REGEXP."},
      {"flush-lines", 1, 2, (Lisp(*)())flush_lines,
       "sFlush lines containing match for regexp: ",
       "Delete lines containing matches for REGEXP."},
      {"delete-matching-lines", 1, 2, (Lisp(*)())flush_lines,
       "sFlush lines containing match for regexp: ",
       "Delete lines containing matches for REGEXP."},
  };
  for (size_t i = 0; i < sizeof(functions) / sizeof(*functions); i++) {
    lisp_c_define_gsubr(functions[i].name, functions[i].required,
                        functions[i].optional, 0, functions[i].function);
    if (functions[i].interactive)
      finish_command(functions[i].name, functions[i].interactive,
                     functions[i].documentation);
  }
  lisp_c_define_gsubr("match-data", 0, 0, 1, match_data);
  lisp_c_define_gsubr("replace-regexp-in-string", 0, 0, 1,
                      replace_regexp_in_string);
  register_raw_key_interceptor(key_interceptor);
}
