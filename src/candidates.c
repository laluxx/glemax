/* What completion does with thousands of names at every key.
 *
 * (candidates-rank NAMES FIELD &optional HISTORY SORT)
 *   A new list of NAMES: FIELD itself, then those that its first word starts,
 *   with the same case before; among them those in one of HISTORY, a list of
 *   hash tables, by table and number; and unless SORT is nil, short before long
 *   and then by alphabet.  Without equal neighbours, and also for a list that ends in a number, as those of
 *   `completion-all-completions' do.
 * (candidates-with-words NAMES PATTERN)
 *   The NAMES that contain every word of PATTERN, in any order.
 * (buffer-words PREFIX &optional LIMIT)
 *   The words of the buffer that have PREFIX, ignoring case, as (WORD . PLACE)
 *   with the nearest first; not the one around point. */
#include "buffer.h"
#include "candidates.h"
#include "lisp_internal.h"
#include "rope.h"
#include "syntax.h"
#include <ctype.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <wctype.h>

typedef struct {
  Lisp value;
  const char *name;
  size_t length, order;
  int64_t history;
  int prefix; // 0: FIELD, 1: it starts so, 2: but for case, 3: no
} Candidate;

static bool sort_by_name;

static int compare(const void *left, const void *right) {
  const Candidate *a = left, *b = right;
  if (a->prefix != b->prefix)
    return a->prefix - b->prefix;
  if (a->history != b->history)
    return a->history < b->history ? -1 : 1;
  if (sort_by_name) {
    if (a->length != b->length)
      return a->length < b->length ? -1 : 1;
    int order = strcmp(a->name, b->name);
    if (order)
      return order;
  }
  return a->order < b->order ? -1 : a->order > b->order;
}

static Lisp rank(Lisp names, Lisp field, Lisp history, Lisp sort) {
  if (!lisp_is_string(field))
    lisp_wrong_type_arg("candidates-rank", 2, field);
  const char *start = lisp_c_string(field);
  size_t start_length = strcspn(start, " "), count = 0, capacity = 256;
  Candidate *all = malloc(capacity * sizeof(*all));
  if (!all)
    abort();
  for (; lisp_is_cons(names); names = lisp_cdr_borrowed(names)) {
    Lisp name = lisp_car_borrowed(names);
    if (!lisp_is_string(name))
      continue;
    if (count == capacity) {
      capacity *= 2;
      all = realloc(all, capacity * sizeof(*all));
      if (!all)
        abort();
    }
    Candidate *it = &all[count];
    *it = (Candidate){.value = name, .name = lisp_c_string(name),
                      .length = lisp_string_length(name), .order = count,
                      .history = INT64_MAX};
    it->prefix = !strcmp(it->name, start)                      ? 0
                 : !strncmp(it->name, start, start_length)     ? 1
                 : !strncasecmp(it->name, start, start_length) ? 2
                                                               : 3;
    int64_t table = 0;
    for (Lisp each = history; each && lisp_is_cons(each) &&
                              it->history == INT64_MAX;
         each = lisp_cdr_borrowed(each), table++) {
      Lisp arguments[] = {name, lisp_car_borrowed(each)};
      Lisp found = lisp_call_named("gethash", 2, arguments);
      if (lisp_is_int(found))
        it->history = table * ((int64_t)1 << 40) + lisp_c_int(found);
      lisp_drop(&found);
    }
    count++;
  }
  sort_by_name = lisp_is_true(sort);
  qsort(all, count, sizeof(*all), compare);
  LispVec items = {0};
  for (size_t i = 0; i < count; i++)
    if (!i || strcmp(all[i].name, all[i - 1].name) != 0)
      lisp_vec_push(&items, lisp_own(all[i].value));
  free(all);
  return lisp_vec_to_list(&items);
}

static char small(char character) {
  return character >= 'A' && character <= 'Z' ? (char)(character + 32)
                                              : character;
}

static bool has_word(const char *name, const char *word, size_t length,
                     bool exact) {
  const char first = *word, other = exact ? first : (char)toupper(first);
  for (; *name; name++) {
    if (*name != first && *name != other)
      continue;
    size_t same = 1;
    while (same < length && (exact ? name[same] : small(name[same])) == word[same])
      same++;
    if (same == length)
      return true;
  }
  return false;
}

bool candidate_has_words(const char *name, const char *pattern) {
  for (;;) {
    pattern += strspn(pattern, " ");
    size_t length = strcspn(pattern, " ");
    if (!length)
      return true;
    bool exact = false;
    for (size_t i = 0; i < length; i++)
      exact = exact || isupper((unsigned char)pattern[i]);
    if (!has_word(name, pattern, length, exact))
      return false;
    pattern += length;
  }
}

static Lisp with_words(Lisp names, Lisp pattern) {
  if (!lisp_is_string(pattern))
    lisp_wrong_type_arg("candidates-with-words", 2, pattern);
  LispVec items = {0};
  for (; lisp_is_cons(names); names = lisp_cdr_borrowed(names)) {
    Lisp name = lisp_car_borrowed(names);
    if (lisp_is_string(name) &&
        candidate_has_words(lisp_c_string(name), lisp_c_string(pattern)))
      lisp_vec_push(&items, lisp_own(name));
  }
  return lisp_vec_to_list(&items);
}

/// Words

typedef struct {
  size_t start, length, distance, place; // Bytes, but for PLACE
} Word;

static const char *words_text;

static int compare_names(const void *left, const void *right) {
  const Word *a = left, *b = right;
  size_t length = a->length < b->length ? a->length : b->length;
  int order = memcmp(words_text + a->start, words_text + b->start, length);
  if (order)
    return order;
  if (a->length != b->length)
    return a->length < b->length ? -1 : 1;
  return a->distance < b->distance ? -1 : a->distance > b->distance;
}

static int compare_distance(const void *left, const void *right) {
  const Word *a = left, *b = right;
  return a->distance < b->distance ? -1 : a->distance > b->distance;
}

static Lisp buffer_words(Lisp prefix, Lisp limit) {
  if (!lisp_is_string(prefix))
    lisp_wrong_type_arg("buffer-words", 1, prefix);
  const char *start = lisp_c_string(prefix);
  size_t start_length = strlen(start);
  size_t most = lisp_is_int(limit) ? (size_t)lisp_c_int(limit) : SIZE_MAX;
  size_t length = 0;
  char *text = rope_to_string(current_buffer->rope, &length);
  size_t point = rope_char_to_byte(current_buffer->rope, current_buffer->pt);
  bool part[256]; // Of a word
  Syntax syntax = syntax_of(current_buffer);
  for (int c = 0; c < 256; c++)
    part[c] = c >= 128 || syntax_class(&syntax, (uint32_t)c) == WORD;
  Word *words = NULL;
  size_t count = 0, capacity = 0, characters = 0;
  for (size_t at = 0; at < length;) {
    size_t from = at, place = characters;
    while (at < length && part[(unsigned char)text[at]]) {
      characters += ((unsigned char)text[at] & 0xC0) != 0x80;
      at++;
    }
    size_t size = at - from;
    if (size > 1 && size > start_length && !(point >= from && point <= at) &&
        !isdigit((unsigned char)text[from]) &&
        strncasecmp(text + from, start, start_length) == 0) {
      if (count == capacity) {
        capacity = capacity ? capacity * 2 : 256;
        words = realloc(words, capacity * sizeof(*words));
        if (!words)
          abort();
      }
      words[count++] =
          (Word){.start = from, .length = size, .place = place,
                 .distance = from > point ? from - point : point - at};
    }
    if (at < length) {
      characters += ((unsigned char)text[at] & 0xC0) != 0x80;
      at++;
    }
  }
  words_text = text;
  if (count)
    qsort(words, count, sizeof(*words), compare_names);
  size_t kept = 0;
  for (size_t i = 0; i < count; i++)
    if (!kept || words[kept - 1].length != words[i].length ||
        memcmp(text + words[kept - 1].start, text + words[i].start,
               words[i].length) != 0)
      words[kept++] = words[i];
  if (kept)
    qsort(words, kept, sizeof(*words), compare_distance);
  LispVec items = {0};
  for (size_t i = 0; i < kept && i < most; i++) {
    Lisp word = lisp_string_n(text + words[i].start, words[i].length);
    Lisp place = lisp_from_size_t(words[i].place);
    lisp_vec_push(&items, lisp_cons(word, place));
    lisp_drop(&word);
    lisp_drop(&place);
  }
  free(words);
  free(text);
  return lisp_vec_to_list(&items);
}

/// The cost of a match for the `flex' style, from minibuf.c of Emacs

typedef struct {
  uint32_t *characters;
  int length;
} Characters;

static Characters characters_of(Lisp string, bool fold) {
  const char *text = lisp_c_string(string);
  size_t size = strlen(text);
  Characters all = {.characters = malloc((size + 1) * sizeof(uint32_t))};
  if (!all.characters)
    abort();
  for (size_t at = 0; at < size;) {
    size_t bytes = 1;
    uint32_t c = utf8_decode(text + at, size - at, &bytes);
    all.characters[all.length++] = fold ? (uint32_t)towlower((wint_t)c) : c;
    at += bytes ? bytes : 1;
  }
  return all;
}

/* The algorithm of Gotoh: MATCH[i][j] is the least cost if character i of the
 * pattern is character j of the string, GAP[i][j] if there is a gap at j. */
static Lisp flex_cost(Lisp pattern, Lisp string) {
  enum { MOST = 128 * 512, OPEN = 10, EXTEND = 1, INFINITE = INT_MAX / 2 };
  if (!lisp_is_string(pattern))
    lisp_wrong_type_arg("completion--flex-cost-gotoh", 1, pattern);
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("completion--flex-cost-gotoh", 2, string);
  bool fold = lisp_get_bool("completion-ignore-case", false);
  Characters a = characters_of(pattern, fold), b = characters_of(string, fold);
  int width = b.length + 1, size = (a.length + 1) * width;
  int common = 0;
  for (int j = 0; j < b.length && common < a.length; j++)
    common += b.characters[j] == a.characters[common];
  Lisp result = lisp_own(LISP_NIL);
  if (!a.length || !b.length || size > MOST || common < a.length)
    goto done;

  static int match[MOST], gap[MOST];
#define AT(matrix, i, j) ((matrix)[((i) + 1) * width + (j) + 1])
  for (int i = 0; i < size; i++)
    match[i] = gap[i] = INFINITE;
  for (int j = 0; j < width; j++)
    gap[j] = OPEN / 2;
  gap[0] = 0;
  int first = 0; // Match of the row above
  for (int i = 0; i < a.length; i++) {
    bool seen = false;
    for (int j = first; j < b.length; j++) {
      if (a.characters[i] == b.characters[j]) {
        if (!seen)
          first = j;
        seen = true;
        int after_match = AT(match, i - 1, j - 1), after_gap = AT(gap, i - 1, j - 1);
        AT(match, i, j) = after_match < after_gap ? after_match : after_gap;
      }
      int opened = AT(match, i, j - 1) + OPEN, longer = AT(gap, i, j - 1) + EXTEND;
      AT(gap, i, j) = opened < longer ? opened : longer;
    }
  }
  int best = INFINITE, last = -1;
  for (int j = 0; j < b.length; j++)
    if (AT(match, a.length - 1, j) < best) {
      best = AT(match, a.length - 1, j);
      last = j;
    }
  if (last < 0)
    goto done;
  for (int i = a.length - 1, j = last; i >= 0; i--) {
    if (i < a.length - 1)
      do
        j--;
      while (j >= 0 && AT(match, i, j) >= AT(gap, i, j));
    Lisp place = lisp_int(j), longer = lisp_cons(place, result);
    lisp_drop(&place);
    lisp_drop(&result);
    result = longer;
  }
#undef AT
  Lisp cost = lisp_int(best), whole = lisp_cons(cost, result);
  lisp_drop(&cost);
  lisp_drop(&result);
  result = whole;
done:
  free(a.characters);
  free(b.characters);
  return result;
}

void init_candidates_bindings(void) {
  lisp_c_define_gsubr("completion--flex-cost-gotoh", 2, 0, 0, flex_cost);
  lisp_c_define_gsubr("candidates-rank", 2, 2, 0, rank);
  lisp_c_define_gsubr("candidates-with-words", 2, 0, 0, with_words);
  lisp_c_define_gsubr("buffer-words", 1, 1, 0, buffer_words);
}
