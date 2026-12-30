/* The everyday functions of Emacs Lisp on lists, strings and numbers, after
 * data.c, fns.c, floatfns.c, subr.el and subr-x.el.
 *
 * Lists are immutable once they are in the image, so the functions that may
 * reuse their argument in Emacs return a new list here. */
#include <unistd.h>
#include "elisp.h"
#include "lisp.h"
#include "keymaps.h"
#include "marker.h"
#include "tables.h"
#include "lisp_internal.h"
#include "rope.h"
#include "string_props.h"
#include <ctype.h>
#include <float.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <wctype.h>

/// Helpers

static bool given(Lisp argument) {
  return !LISP_UNBOUND_P(argument) && !lisp_nil_p(argument);
}

static const char *string_of(const char *function, int position, Lisp value) {
  if (lisp_is_symbol(value))
    return lisp_symbol_name(value);
  if (!lisp_is_string(value))
    lisp_wrong_type_arg(function, position, value);
  return lisp_c_string(value);
}

static int64_t integer_of(const char *function, int position, Lisp value) {
  if (!lisp_is_int(value))
    lisp_wrong_type_arg(function, position, value);
  return lisp_c_int(value);
}

static double number_of(const char *function, int position, Lisp value) {
  Marker *marker = marker_of(value);
  if (marker)
    return (double)marker->position;
  if (!lisp_is_number(value))
    lisp_wrong_type_arg(function, position, value);
  return lisp_c_double(value);
}

static void need_list(const char *function, int position, Lisp value) {
  if (!lisp_nil_p(value) && !lisp_is_cons(value))
    lisp_wrong_type_arg(function, position, value);
}

/* The elements of a sequence. */
static LispVec items_of(const char *function, int position, Lisp sequence) {
  LispVec items = {0};
  if (lisp_is_keymap(sequence)) /* A list in Emacs; nobody wants its parts */
    return items;
  if (lisp_is_string(sequence)) {
    const char *text = lisp_c_string(sequence);
    size_t length = lisp_string_length(sequence);
    for (size_t at = 0; at < length;) {
      size_t width = 0;
      lisp_vec_push(&items, lisp_int(utf8_decode(text + at, length - at, &width)));
      at += width ? width : 1;
    }
  } else if (lisp_is_vector(sequence)) {
    for (size_t i = 0; i < lisp_c_vector_length(sequence); i++)
      lisp_vec_push(&items, lisp_c_vector_ref(sequence, i));
  } else {
    need_list(function, position, sequence);
    for (; lisp_is_cons(sequence); sequence = lisp_cdr_borrowed(sequence))
      lisp_vec_push(&items, lisp_own(lisp_car_borrowed(sequence)));
  }
  return items;
}

/* The list of ITEMS from FROM on, before TAIL.  Consumes ITEMS. */
static Lisp list_of(LispVec *items, size_t from, Lisp tail) {
  Lisp list = lisp_own(tail);
  for (size_t i = items->count; i-- > 0;) {
    if (i >= from) {
      Lisp cell = lisp_cons(items->items[i], list);
      lisp_drop(&list);
      list = cell;
    }
    lisp_drop(&items->items[i]);
  }
  free(items->items);
  *items = (LispVec){0};
  return list;
}

static Lisp call(const char *function, Lisp f, size_t count, Lisp *arguments) {
  Lisp called = lisp_called_function(function, f);
  Lisp result = lisp_call(called, count, arguments);
  lisp_drop(&called);
  return result;
}

/// Lists

static Lisp mapcar(Lisp f, Lisp sequence) {
  LispVec items = items_of("mapcar", 2, sequence);
  Lisp called = lisp_called_function("mapcar", f);
  for (size_t i = 0; i < items.count; i++) {
    Lisp value = lisp_call(called, 1, &items.items[i]);
    lisp_drop(&items.items[i]);
    items.items[i] = value;
  }
  lisp_drop(&called);
  return list_of(&items, 0, LISP_NIL);
}

/* The elements of SEQUENCE for which PREDICATE holds. */
static Lisp reversed(Lisp sequence) {
  if (lisp_is_string(sequence)) {
    LispVec characters = items_of("reverse", 1, sequence);
    char *text = malloc(characters.count * 4 + 1), *end = text;
    for (size_t i = characters.count; i--;) {
      end += utf8_encode((uint32_t)lisp_to_int(characters.items[i]), end);
      lisp_drop(&characters.items[i]);
    }
    *end = '\0';
    characters.count = 0;
    Lisp empty = list_of(&characters, 0, LISP_NIL), result = lisp_string(text);
    lisp_drop(&empty);
    free(text);
    return result;
  }
  if (!lisp_is_cons(sequence) && !lisp_nil_p(sequence))
    lisp_wrong_type_arg("reverse", 1, sequence);
  return lisp_reverse(sequence);
}

static Lisp filter(Lisp predicate, Lisp sequence) {
  LispVec items = items_of("seq-filter", 2, sequence);
  Lisp called = lisp_called_function("seq-filter", predicate);
  size_t kept = 0;
  for (size_t i = 0; i < items.count; i++) {
    Lisp item = items.items[i];
    Lisp value = lisp_call(called, 1, &item);
    if (lisp_is_true(value))
      items.items[kept++] = item;
    else
      lisp_drop(&item);
    lisp_drop(&value);
  }
  items.count = kept;
  lisp_drop(&called);
  return list_of(&items, 0, LISP_NIL);
}

static Lisp mapc(Lisp f, Lisp sequence) {
  Lisp values = mapcar(f, sequence);
  lisp_drop(&values);
  return lisp_own(sequence);
}

static Lisp mapcan(Lisp f, Lisp sequence) {
  Lisp lists = mapcar(f, sequence);
  Lisp result = lisp_append(lists);
  lisp_drop(&lists);
  return result;
}

static Lisp concat(Lisp sequences);

static Lisp mapconcat(Lisp f, Lisp sequence, Lisp separator) {
  if (given(separator))
    string_of("mapconcat", 3, separator);
  Lisp values = mapcar(f, sequence);
  LispVec parts = {0};
  for (Lisp rest = values; lisp_is_cons(rest); rest = lisp_cdr_borrowed(rest)) {
    if (rest != values && given(separator))
      lisp_vec_push(&parts, lisp_own(separator));
    lisp_vec_push(&parts, lisp_car(rest));
  }
  Lisp list = lisp_own(LISP_NIL);
  while (parts.count) {
    Lisp part = parts.items[--parts.count], rest = list;
    list = lisp_cons(part, rest);
    lisp_drop(&part);
    lisp_drop(&rest);
  }
  lisp_vec_free(&parts);
  Lisp result = concat(list);
  lisp_drop(&list);
  lisp_drop(&values);
  return result;
}

static Lisp rest_from(const char *function, int64_t count, Lisp list) {
  need_list(function, 2, list);
  for (; count > 0 && lisp_is_cons(list); count--)
    list = lisp_cdr_borrowed(list);
  return list;
}

static Lisp nthcdr(Lisp count, Lisp list) {
  return lisp_own(rest_from("nthcdr", integer_of("nthcdr", 1, count), list));
}

static Lisp nth(Lisp count, Lisp list) {
  Lisp rest = rest_from("nth", integer_of("nth", 1, count), list);
  return lisp_own(lisp_is_cons(rest) ? lisp_car_borrowed(rest) : LISP_NIL);
}

static Lisp elt(Lisp sequence, Lisp index) {
  if (lisp_nil_p(sequence) || lisp_is_cons(sequence))
    return nth(index, sequence);
  int64_t wanted = integer_of("elt", 2, index);
  LispVec items = items_of("elt", 1, sequence);
  bool found = wanted >= 0 && (size_t)wanted < items.count;
  Lisp value = found ? lisp_own(items.items[wanted]) : NULL;
  Lisp list = list_of(&items, 0, LISP_NIL);
  lisp_drop(&list);
  if (!found)
    lisp_throw("args-out-of-range", lisp_list2(sequence, index));
  return value;
}

static Lisp last(Lisp list, Lisp count) {
  need_list("last", 1, list);
  int64_t wanted = given(count) ? integer_of("last", 2, count) : 1;
  int64_t length = (int64_t)lisp_length(list);
  return lisp_own(rest_from("last", length - wanted, list));
}

static Lisp butlast(Lisp list, Lisp count) {
  int64_t without = given(count) ? integer_of("butlast", 2, count) : 1;
  if (without <= 0)
    return lisp_own(list);
  LispVec items = items_of("butlast", 1, list);
  while (without-- > 0 && items.count)
    lisp_drop(&items.items[--items.count]);
  return list_of(&items, 0, LISP_NIL);
}

static Lisp copy_sequence(Lisp sequence) {
  if (lisp_is_string(sequence))
    return lisp_string_n(lisp_c_string(sequence), lisp_string_length(sequence));
  Vector *vector = vector_of(sequence);
  if (vector) {
    LispVec all = {0};
    for (size_t i = 0; i < vector->count; i++)
      lisp_vec_push(&all, lisp_own(vector->items[i]));
    Lisp copy = vector_create(all.count, all.items);
    vector_of(copy)->record = vector->record;
    free(all.items);
    return copy;
  }
  LispVec items = items_of("copy-sequence", 1, sequence);
  return list_of(&items, 0, LISP_NIL);
}

static Lisp make_list(Lisp count, Lisp value) {
  LispVec items = {0};
  for (int64_t left = integer_of("make-list", 1, count); left > 0; left--)
    lisp_vec_push(&items, lisp_own(value));
  return list_of(&items, 0, LISP_NIL);
}

static Lisp number_sequence(Lisp from, Lisp to, Lisp step) {
  int64_t at = integer_of("number-sequence", 1, from);
  if (!given(to))
    return lisp_list1(from);
  int64_t end = integer_of("number-sequence", 2, to);
  int64_t by = given(step) ? integer_of("number-sequence", 3, step) : 1;
  if (!by && at != end)
    lisp_errorf("number-sequence", "The step size must not be zero");
  LispVec items = {0};
  for (; by > 0 ? at <= end : by < 0 ? at >= end : !items.count; at += by)
    lisp_vec_push(&items, lisp_int(at));
  return list_of(&items, 0, LISP_NIL);
}

static Lisp memql(Lisp item, Lisp list) {
  need_list("memql", 2, list);
  while (lisp_is_cons(list) && !lisp_eq(item, lisp_car_borrowed(list)))
    list = lisp_cdr_borrowed(list);
  return lisp_own(lisp_is_cons(list) ? list : LISP_NIL);
}

static Lisp associated(const char *function, Lisp key, Lisp alist, bool value,
                       bool (*same)(Lisp, Lisp), Lisp test) {
  need_list(function, 2, alist);
  for (; lisp_is_cons(alist); alist = lisp_cdr_borrowed(alist)) {
    Lisp pair = lisp_car_borrowed(alist);
    if (!lisp_is_cons(pair))
      continue;
    Lisp candidate = value ? lisp_cdr_borrowed(pair) : lisp_car_borrowed(pair);
    bool found;
    if (given(test)) {
      Lisp result = call(function, test, 2, (Lisp[]){key, candidate});
      found = lisp_true_p(result);
      lisp_drop(&result);
    } else {
      found = same(key, candidate);
    }
    if (found)
      return lisp_own(pair);
  }
  return lisp_own(LISP_NIL);
}

static Lisp assoc(Lisp key, Lisp alist, Lisp test) {
  return associated("assoc", key, alist, false, lisp_equal, test);
}
static Lisp rassoc(Lisp value, Lisp alist) {
  return associated("rassoc", value, alist, true, lisp_equal, LISP_NIL);
}
static Lisp rassq(Lisp value, Lisp alist) {
  return associated("rassq", value, alist, true, lisp_eq, LISP_NIL);
}

static Lisp alist_get(Lisp key, Lisp alist, Lisp fallback, Lisp remove,
                      Lisp test) {
  (void)remove;
  Lisp pair = associated("alist-get", key, alist, false, lisp_eq,
                         given(test) ? test : LISP_NIL);
  Lisp value = lisp_own(lisp_is_cons(pair) ? lisp_cdr_borrowed(pair)
                        : given(fallback)  ? fallback
                                           : LISP_NIL);
  lisp_drop(&pair);
  return value;
}

/* The part of PLIST that starts with KEY. */
static Lisp property(Lisp plist, Lisp key) {
  while (lisp_is_cons(plist) && !lisp_eq(lisp_car_borrowed(plist), key)) {
    plist = lisp_cdr_borrowed(plist);
    if (lisp_is_cons(plist))
      plist = lisp_cdr_borrowed(plist);
  }
  return lisp_is_cons(plist) ? plist : LISP_NIL;
}

static Lisp plist_member(Lisp plist, Lisp key) {
  return lisp_own(property(plist, key));
}

static Lisp plist_get(Lisp plist, Lisp key) {
  Lisp rest = property(plist, key);
  rest = lisp_is_cons(rest) ? lisp_cdr_borrowed(rest) : LISP_NIL;
  return lisp_own(lisp_is_cons(rest) ? lisp_car_borrowed(rest) : LISP_NIL);
}

static Lisp plist_put(Lisp plist, Lisp key, Lisp value) {
  LispVec items = items_of("plist-put", 1, plist);
  size_t at = 0;
  while (at + 1 < items.count && !lisp_eq(items.items[at], key))
    at += 2;
  if (at + 1 < items.count) {
    lisp_drop(&items.items[at + 1]);
    items.items[at + 1] = lisp_own(value);
  } else {
    lisp_vec_push(&items, lisp_own(key));
    lisp_vec_push(&items, lisp_own(value));
  }
  return list_of(&items, 0, LISP_NIL);
}

static bool precedes(Lisp before, Lisp a, Lisp b) {
  Lisp result = lisp_call(before, 2, (Lisp[]){a, b});
  bool yes = lisp_true_p(result);
  lisp_drop(&result);
  return yes;
}

static void merge_sort(Lisp before, Lisp *items, Lisp *space, size_t count) {
  if (count < 2)
    return;
  size_t half = count / 2;
  merge_sort(before, items, space, half);
  merge_sort(before, items + half, space, count - half);
  memcpy(space, items, half * sizeof(*items));
  size_t left = 0, right = half, to = 0;
  while (left < half && right < count)
    items[to++] = precedes(before, items[right], space[left]) ? items[right++]
                                                              : space[left++];
  memcpy(items + to, space + left, (half - left) * sizeof(*items));
}

static Lisp sort(Lisp sequence, Lisp predicate) {
  LispVec items = items_of("sort", 1, sequence);
  Lisp before = lisp_called_function("sort", predicate);
  Lisp *space = malloc((items.count + 1) * sizeof(*space));
  if (space)
    merge_sort(before, items.items, space, items.count);
  free(space);
  lisp_drop(&before);
  return list_of(&items, 0, LISP_NIL);
}

/* The list, vector or string SEQUENCE without what is `equal' to ITEM. */
static Lisp without(Lisp item, Lisp sequence) {
  LispVec items = items_of("delete", 2, sequence), kept = {0};
  for (size_t i = 0; i < items.count; i++)
    if (lisp_equal(item, items.items[i]))
      lisp_drop(&items.items[i]);
    else
      lisp_vec_push(&kept, items.items[i]);
  bool all = kept.count == items.count;
  free(items.items);
  Lisp list = list_of(&kept, 0, LISP_NIL);
  if (!all && (lisp_is_pair(sequence) || lisp_nil_p(sequence)))
    return list;
  Lisp result;
  if (all) {
    result = lisp_own(sequence);
  } else {
    Lisp kind = lisp_symbol(lisp_is_string(sequence) ? "string" : "vector");
    result = lisp_call_named("seq-into", 2, (Lisp[]){list, kind});
    lisp_drop(&kind);
  }
  lisp_drop(&list);
  return result;
}

static Lisp delete_dups(Lisp list) {
  LispVec items = items_of("delete-dups", 1, list), kept = {0};
  for (size_t i = 0; i < items.count; i++) {
    bool seen = false;
    for (size_t j = 0; j < kept.count && !seen; j++)
      seen = lisp_equal(kept.items[j], items.items[i]);
    if (seen)
      lisp_drop(&items.items[i]);
    else
      lisp_vec_push(&kept, items.items[i]);
  }
  free(items.items);
  return list_of(&kept, 0, LISP_NIL);
}

static Lisp car_safe(Lisp value) {
  return lisp_own(lisp_is_cons(value) ? lisp_car_borrowed(value) : LISP_NIL);
}
static Lisp cdr_safe(Lisp value) {
  return lisp_own(lisp_is_cons(value) ? lisp_cdr_borrowed(value) : LISP_NIL);
}
static Lisp cdar(Lisp value) {
  Lisp first = lisp_car(value);
  Lisp result = lisp_cdr(first);
  lisp_drop(&first);
  return result;
}

/// Predicates

static Lisp eq(Lisp a, Lisp b) { return lisp_bool(lisp_eq(a, b)); }
static Lisp stringp(Lisp v) { return lisp_bool(lisp_is_string(v)); }
static Lisp numberp(Lisp v) { return lisp_bool(lisp_is_number(v)); }
static Lisp integerp(Lisp v) { return lisp_bool(lisp_is_int(v)); }
static Lisp floatp(Lisp v) { return lisp_bool(lisp_is_float(v)); }
static Lisp atom(Lisp v) { return lisp_bool(!lisp_is_cons(v)); }
static Lisp listp(Lisp v) {
  return lisp_bool(lisp_nil_p(v) || lisp_is_cons(v));
}
static Lisp natnump(Lisp v) {
  return lisp_bool(lisp_is_int(v) && lisp_c_int(v) >= 0);
}
static Lisp zerop(Lisp v) {
  return lisp_bool(number_of("zerop", 1, v) == 0.0);
}
static Lisp functionp(Lisp v) {
  if (!lisp_is_symbol(v))
    return lisp_bool(lisp_is_procedure(v));
  if (elisp_knows_macro(lisp_symbol_name(v)))
    return lisp_bool(false);
  return lisp_call_named("fboundp", 1, &v);
}

static Lisp boundp(Lisp symbol) {
  if (lisp_nil_p(symbol) || lisp_is_eq(symbol, LISP_T))
    return lisp_own(LISP_T);
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("boundp", 1, symbol);
  bool found = false;
  Lisp value = lisp_symbol_value(symbol, &found);
  /* Functions and variables share their names.  What a variable holds has the
   * name of another function, or none. */
  bool bound = found;
  if (bound && lisp_is_procedure(value)) {
    const char *name = NULL;
    size_t minimum, maximum;
    monad_error_t error = {0};
    (void)monad_value_procedure_info(value, &name, &minimum, &maximum, &error);
    char builtin[256];
    snprintf(builtin, sizeof(builtin), "builtin-%s", lisp_symbol_name(symbol));
    Lisp function = lisp_host_primitive(builtin);
    bound = !function && (!name || !*name || name[0] == '<');
    lisp_drop(&function);
  }
  lisp_drop(&value);
  return lisp_bool(bound);
}

static Lisp symbol_value(Lisp symbol) {
  if (!lisp_is_symbol(symbol))
    lisp_wrong_type_arg("symbol-value", 1, symbol);
  bool found = false;
  Lisp value = lisp_symbol_value(symbol, &found);
  if (!found) {
    lisp_drop(&value);
    lisp_throw("void-variable", lisp_list1(symbol));
  }
  return value;
}

static Lisp intern(Lisp name) {
  return lisp_symbol(string_of("intern", 1, name));
}
static Lisp ignore(Lisp arguments) {
  (void)arguments;
  return lisp_own(LISP_NIL);
}

/// Numbers

static Lisp extreme(const char *function, Lisp first, Lisp rest, int sign) {
  Lisp best = first;
  double value = number_of(function, 1, first);
  for (; lisp_is_cons(rest); rest = lisp_cdr_borrowed(rest)) {
    double other = number_of(function, 2, lisp_car_borrowed(rest));
    if (sign * other > sign * value) {
      best = lisp_car_borrowed(rest);
      value = other;
    }
  }
  Marker *marker = marker_of(best); /* The number, not the marker */
  return marker ? lisp_from_size_t(marker->position) : lisp_own(best);
}
static Lisp greatest(Lisp first, Lisp rest) {
  return extreme("max", first, rest, 1);
}
static Lisp least(Lisp first, Lisp rest) {
  return extreme("min", first, rest, -1);
}

static Lisp absolute(Lisp value) {
  if (lisp_is_int(value))
    return lisp_int(llabs(lisp_c_int(value)));
  return lisp_float(fabs(number_of("abs", 1, value)));
}

static _Noreturn void divided_by_zero(void) {
  lisp_throw("arith-error", lisp_own(LISP_NIL));
  abort();
}

static Lisp modulo(Lisp a, Lisp b) {
  if (lisp_is_int(a) && lisp_is_int(b)) {
    int64_t x = lisp_c_int(a), y = lisp_c_int(b);
    if (!y)
      divided_by_zero();
    int64_t left = y == -1 ? 0 : x % y;
    return lisp_int(left && (left < 0) != (y < 0) ? left + y : left);
  }
  double x = number_of("mod", 1, a), y = number_of("mod", 2, b);
  double left = fmod(x, y);
  return lisp_float(left != 0.0 && (left < 0) != (y < 0) ? left + y : left);
}

static Lisp rounded(const char *function, Lisp value, Lisp divisor,
                    double (*how)(double)) {
  if (lisp_is_int(value) && !given(divisor))
    return lisp_own(value);
  double x = number_of(function, 1, value);
  if (given(divisor)) {
    double y = number_of(function, 2, divisor);
    if (y == 0.0)
      divided_by_zero();
    x /= y;
  }
  return lisp_int((int64_t)how(x));
}
static Lisp floor_of(Lisp a, Lisp b) { return rounded("floor", a, b, floor); }
static Lisp ceiling(Lisp a, Lisp b) { return rounded("ceiling", a, b, ceil); }
static Lisp round_of(Lisp a, Lisp b) { return rounded("round", a, b, rint); }
static Lisp truncate_of(Lisp a, Lisp b) {
  return rounded("truncate", a, b, trunc);
}

static Lisp to_float(Lisp v) { return lisp_float(number_of("float", 1, v)); }
static Lisp square_root(Lisp v) {
  return lisp_float(sqrt(number_of("sqrt", 1, v)));
}
static Lisp expt(Lisp base, Lisp power) {
  if (!lisp_is_int(base) || !lisp_is_int(power) || lisp_c_int(power) < 0)
    return lisp_float(
        pow(number_of("expt", 1, base), number_of("expt", 2, power)));
  uint64_t result = 1, factor = (uint64_t)lisp_c_int(base);
  for (int64_t left = lisp_c_int(power); left; left >>= 1, factor *= factor)
    if (left & 1)
      result *= factor;
  return lisp_int((int64_t)result);
}

static Lisp random_number(Lisp limit) {
  int64_t bits = (int64_t)random() << 31 ^ random();
  return lisp_int(lisp_is_int(limit) && lisp_c_int(limit) > 0
                      ? bits % lisp_c_int(limit)
                      : bits);
}

#define BITWISE(name, start, operator)                                         \
  static Lisp name(Lisp numbers) {                                             \
    int64_t result = start;                                                    \
    for (; lisp_is_cons(numbers); numbers = lisp_cdr_borrowed(numbers))        \
      result operator integer_of(#name, 1, lisp_car_borrowed(numbers));        \
    return lisp_int(result);                                                   \
  }
BITWISE(logand, -1, &=)
BITWISE(logior, 0, |=)
BITWISE(logxor, 0, ^=)

static Lisp lognot(Lisp v) { return lisp_int(~integer_of("lognot", 1, v)); }
static Lisp ash(Lisp value, Lisp count) {
  int64_t bits = integer_of("ash", 1, value), by = integer_of("ash", 2, count);
  if (by >= 0)
    return lisp_int(by > 63 ? 0 : (int64_t)((uint64_t)bits << by));
  return lisp_int(bits >> (by < -63 ? 63 : -by));
}

static Lisp string_to_number(Lisp string, Lisp base) {
  const char *text = string_of("string-to-number", 1, string);
  int radix = given(base) ? (int)integer_of("string-to-number", 2, base) : 10;
  text += strspn(text, " \t");
  char *end;
  long long integer = strtoll(text, &end, radix);
  if (radix != 10)
    return lisp_int(integer);
  /* A float has digits after its point or exponent, and no hexadecimal. */
  const char *digits = text + (*text == '-' || *text == '+');
  const char *point = digits + strspn(digits, "0123456789");
  const char *rest = point;
  bool real = false;
  if (*rest == '.' && isdigit((unsigned char)rest[1])) {
    real = true;
    rest += 1 + strspn(rest + 1, "0123456789");
  }
  if ((rest > digits) && (*rest == 'e' || *rest == 'E')) {
    const char *exponent = rest + 1 + (rest[1] == '-' || rest[1] == '+');
    real |= isdigit((unsigned char)*exponent) != 0;
  }
  return real ? lisp_float(strtod(text, NULL)) : lisp_int(integer);
}

/// Strings

static Lisp with_case(Lisp value, bool upper) {
  if (lisp_is_int(value))
    return lisp_int(upper ? towupper((wint_t)lisp_c_int(value))
                          : towlower((wint_t)lisp_c_int(value)));
  return lisp_call_named(upper ? "string-upcase" : "string-downcase", 1,
                         &value);
}
static Lisp upcase(Lisp value) { return with_case(value, true); }
static Lisp downcase(Lisp value) { return with_case(value, false); }

/* Upcase the first letter of each word, and downcase the rest if ALL. */
static Lisp capitalized(const char *function, Lisp value, bool all) {
  if (lisp_is_int(value))
    return upcase(value);
  const char *text = string_of(function, 1, value);
  size_t length = strlen(text), size = 0;
  char *result = malloc(4 * length + 4);
  if (!result)
    lisp_errorf(function, "out of memory");
  bool inside = false;
  for (size_t at = 0; at < length;) {
    size_t width = 0;
    wint_t c = utf8_decode(text + at, length - at, &width);
    bool letter = iswalnum(c);
    wint_t to = !letter ? c : !inside ? towupper(c) : all ? towlower(c) : c;
    size += utf8_encode((uint32_t)to, result + size);
    inside = letter;
    at += width ? width : 1;
  }
  Lisp string = lisp_string_n(result, size);
  free(result);
  return string;
}
static Lisp capitalize(Lisp value) {
  return capitalized("capitalize", value, true);
}
static Lisp upcase_initials(Lisp value) {
  return capitalized("upcase-initials", value, false);
}

/* A symbol stands for its name in comparisons, nil too. */
static const char *name_of(const char *function, int argument, Lisp value) {
  return lisp_nil_p(value)      ? "nil"
         : lisp_is_symbol(value) ? lisp_symbol_name(value)
                                 : string_of(function, argument, value);
}
static int compare(const char *function, Lisp a, Lisp b) {
  return strcmp(name_of(function, 1, a), name_of(function, 2, b));
}
static Lisp string_equal(Lisp a, Lisp b) {
  return lisp_bool(compare("string-equal", a, b) == 0);
}
static Lisp string_lessp(Lisp a, Lisp b) {
  return lisp_bool(compare("string-lessp", a, b) < 0);
}
static Lisp string_greaterp(Lisp a, Lisp b) {
  return lisp_bool(compare("string-greaterp", a, b) > 0);
}

static Lisp char_to_string(Lisp character) {
  int64_t code = integer_of("char-to-string", 1, character);
  char text[8];
  if (code < 0 || code > 0x10FFFF)
    lisp_wrong_type_arg("char-to-string", 1, character);
  return lisp_string_n(text, utf8_encode((uint32_t)code, text));
}

static Lisp string_to_char(Lisp string) {
  const char *text = string_of("string-to-char", 1, string);
  size_t width;
  return lisp_int(*text ? utf8_decode(text, strlen(text), &width) : 0);
}

static Lisp prefix_p(Lisp prefix, Lisp string, Lisp ignore_case) {
  const char *start = string_of("string-prefix-p", 1, prefix);
  const char *text = string_of("string-prefix-p", 2, string);
  return lisp_bool((given(ignore_case) ? strncasecmp : strncmp)(
                       text, start, strlen(start)) == 0);
}

static Lisp suffix_p(Lisp suffix, Lisp string, Lisp ignore_case) {
  const char *end = string_of("string-suffix-p", 1, suffix);
  const char *text = string_of("string-suffix-p", 2, string);
  size_t size = strlen(end), length = strlen(text);
  return lisp_bool(size <= length &&
                   (given(ignore_case) ? strcasecmp : strcmp)(
                       text + length - size, end) == 0);
}

static Lisp string_empty_p(Lisp string) {
  return lisp_bool(!*string_of("string-empty-p", 1, string));
}

static Lisp string_search(Lisp needle, Lisp haystack, Lisp start) {
  const char *wanted = string_of("string-search", 1, needle);
  const char *text = string_of("string-search", 2, haystack);
  int64_t from = given(start) ? integer_of("string-search", 3, start) : 0;
  size_t length = strlen(text);
  if (from < 0 || (size_t)from > lisp_string_characters(text, length))
    lisp_throw("args-out-of-range", lisp_list1(start));
  const char *found =
      strstr(text + lisp_string_byte_offset(text, length, (size_t)from), wanted);
  return found ? lisp_int((int64_t)lisp_string_characters(
                     text, (size_t)(found - text)))
               : lisp_own(LISP_NIL);
}

static Lisp string_replace(Lisp from, Lisp to, Lisp in) {
  const char *old = string_of("string-replace", 1, from);
  const char *new = string_of("string-replace", 2, to);
  const char *text = string_of("string-replace", 3, in);
  size_t skip = strlen(old), size = 0;
  if (!skip)
    lisp_wrong_type_arg("string-replace", 1, from);
  char *result = NULL;
  FILE *out = open_memstream(&result, &size);
  for (const char *found; (found = strstr(text, old)); text = found + skip) {
    fwrite(text, 1, (size_t)(found - text), out);
    fputs(new, out);
  }
  fputs(text, out);
  fclose(out);
  Lisp string = lisp_string_n(result, size);
  free(result);
  return string;
}

static Lisp trimmed(const char *function, Lisp string, bool left, bool right) {
  const char *text = string_of(function, 1, string);
  if (left)
    text += strspn(text, " \t\n\r");
  size_t length = strlen(text);
  while (right && length && strchr(" \t\n\r", text[length - 1]))
    length--;
  return lisp_string_n(text, length);
}
/* Emacs takes regexps for what goes; `elisp--string-trim' knows them. */
static Lisp trimmed_by(const char *function, Lisp string, Lisp left,
                       Lisp right, bool from_left, bool from_right) {
  bool given = lisp_is_string(left) || lisp_is_string(right);
  if (!given)
    return trimmed(function, string, from_left, from_right);
  string_of(function, 1, string);
  Lisp arguments[] = {string, from_left ? lisp_bool(true) : LISP_NIL,
                      left ? left : LISP_NIL,
                      from_right ? lisp_bool(true) : LISP_NIL,
                      right ? right : LISP_NIL};
  return lisp_call_named("elisp--string-trim", 5, arguments);
}
static Lisp string_trim(Lisp s, Lisp left, Lisp right) {
  return trimmed_by("string-trim", s, left, right, true, true);
}
static Lisp string_trim_left(Lisp s, Lisp regexp) {
  return trimmed_by("string-trim-left", s, regexp, NULL, true, false);
}

static Lisp regexp_quote(Lisp string) {
  const char *text = string_of("regexp-quote", 1, string);
  char *quoted = malloc(2 * strlen(text) + 1), *to = quoted;
  if (!quoted)
    lisp_errorf("regexp-quote", "out of memory");
  for (; *text; text++) {
    if (strchr("[*.\\?+^$", *text))
      *to++ = '\\';
    *to++ = *text;
  }
  Lisp result = lisp_string_n(quoted, (size_t)(to - quoted));
  free(quoted);
  return result;
}

static Lisp environment_variable(Lisp name) {
  const char *value = getenv(string_of("getenv", 1, name));
  return value ? lisp_string(value) : lisp_own(LISP_NIL);
}

extern char **environ;

static Lisp environment_variables(void) {
  Lisp list = lisp_own(LISP_NIL);
  for (char **at = environ; at && *at; at++) {
    Lisp text = lisp_string(*at), longer = lisp_cons(text, list);
    lisp_drop(&text);
    lisp_drop(&list);
    list = longer;
  }
  return list;
}

static Lisp edit_serial(void) {
  return lisp_from_int((int64_t)current_buffer->edit_serial);
}

/// File names

static const char *base_name(const char *path) {
  const char *slash = strrchr(path, '/');
  return slash ? slash + 1 : path;
}

/* The dot of the extension of PATH: not one that starts the file's name. */
static const char *extension_dot(const char *path) {
  const char *dot = strrchr(base_name(path), '.');
  return dot && dot != base_name(path) ? dot : NULL;
}

static Lisp file_name_nondirectory(Lisp path) {
  return lisp_string(base_name(string_of("file-name-nondirectory", 1, path)));
}

static Lisp file_name_extension(Lisp path, Lisp period) {
  const char *dot = extension_dot(string_of("file-name-extension", 1, path));
  if (!dot)
    return given(period) ? lisp_string("") : lisp_own(LISP_NIL);
  return lisp_string(dot + !given(period));
}

static Lisp file_name_sans_extension(Lisp path) {
  const char *text = string_of("file-name-sans-extension", 1, path);
  const char *dot = extension_dot(text);
  return dot ? lisp_string_n(text, (size_t)(dot - text)) : lisp_string(text);
}

static Lisp file_name_base(Lisp path) {
  Lisp name = file_name_nondirectory(path);
  Lisp base = file_name_sans_extension(name);
  lisp_drop(&name);
  return base;
}

/* The characters of every sequence, as one string. */
static Lisp concat(Lisp sequences) {
  size_t length = 0, capacity = 64;
  char *text = malloc(capacity);
  for (Lisp at = sequences; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp sequence = lisp_car_borrowed(at);
    if (lisp_nil_p(sequence))
      continue;
    LispVec items = {0};
    bool string = lisp_is_string(sequence);
    if (!string && !lisp_is_cons(sequence) && !lisp_is_vector(sequence)) {
      free(text);
      lisp_wrong_type_arg("concat", 1, sequence);
    }
    if (!string)
      items = items_of("concat", 1, sequence);
    size_t more = string ? lisp_string_length(sequence) : items.count * 4;
    if (length + more + 8 > capacity)
      text = realloc(text, capacity = (length + more + 8) * 2);
    if (string) {
      memcpy(text + length, lisp_c_string(sequence), more);
      length += more;
    }
    for (size_t i = 0; i < items.count; i++) {
      if (!lisp_is_int(items.items[i])) {
        free(text);
        lisp_wrong_type_arg("characterp", 1, items.items[i]);
      }
      length +=
          utf8_encode((uint32_t)lisp_c_int(items.items[i]), text + length);
    }
    lisp_vec_free(&items);
  }
  Lisp result = lisp_string_n(text, length);
  free(text);
  size_t characters = 0;
  for (Lisp at = sequences; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp sequence = lisp_car_borrowed(at);
    if (lisp_is_string(sequence)) {
      size_t more = lisp_string_characters(lisp_c_string(sequence),
                                           lisp_string_length(sequence));
      string_props_copy(sequence, 0, more, result, characters);
      characters += more;
    } else {
      LispVec items = items_of("concat", 1, sequence);
      characters += items.count;
      lisp_vec_free(&items);
    }
  }
  return result;
}

void init_fns(void) {
  static const struct {
    const char *name;
    int required, optional, rest;
    void *function;
  } functions[] = {
      {"mapcar", 2, 0, 0, mapcar},
      {"mapc", 2, 0, 0, mapc},
      {"mapcan", 2, 0, 0, mapcan},
      {"mapconcat", 2, 1, 0, mapconcat},
      {"nthcdr", 2, 0, 0, nthcdr},
      {"nth", 2, 0, 0, nth},
      {"elt", 2, 0, 0, elt},
      {"last", 1, 1, 0, last},
      {"butlast", 1, 1, 0, butlast},
      {"copy-sequence", 1, 0, 0, copy_sequence},
      {"make-list", 2, 0, 0, make_list},
      {"number-sequence", 1, 2, 0, number_sequence},
      {"nreverse", 1, 0, 0, lisp_reverse},
      {"memql", 2, 0, 0, memql},
      {"assoc", 2, 1, 0, assoc},
      {"concat", 0, 0, 1, concat},
      {"builtin-concat", 0, 0, 1, concat},
      {"elisp--concat", 0, 0, 1, concat},
      {"builtin-assoc", 2, 1, 0, assoc},
      {"builtin-filter", 2, 0, 0, filter},
      {"builtin-reverse", 1, 0, 0, reversed},
      {"rassoc", 2, 0, 0, rassoc},
      {"rassq", 2, 0, 0, rassq},
      {"alist-get", 2, 3, 0, alist_get},
      {"plist-get", 2, 0, 0, plist_get},
      {"plist-put", 3, 0, 0, plist_put},
      {"plist-member", 2, 0, 0, plist_member},
      {"remq", 2, 0, 0, lisp_delq},
      {"sort", 2, 0, 0, sort},
      {"delete-dups", 1, 0, 0, delete_dups},
      {"elisp--delete", 2, 0, 0, without},
      {"car-safe", 1, 0, 0, car_safe},
      {"cdr-safe", 1, 0, 0, cdr_safe},
      {"cdar", 1, 0, 0, cdar},
      {"eq", 2, 0, 0, eq},
      {"eql", 2, 0, 0, eq},
      {"stringp", 1, 0, 0, stringp},
      {"numberp", 1, 0, 0, numberp},
      {"integerp", 1, 0, 0, integerp},
      {"floatp", 1, 0, 0, floatp},
      {"natnump", 1, 0, 0, natnump},
      {"zerop", 1, 0, 0, zerop},
      {"atom", 1, 0, 0, atom},
      {"listp", 1, 0, 0, listp},
      {"functionp", 1, 0, 0, functionp},
      {"boundp", 1, 0, 0, boundp},
      {"symbol-value", 1, 0, 0, symbol_value},
      {"intern", 1, 0, 0, intern},
      {"ignore", 0, 0, 1, ignore},
      {"max", 1, 0, 1, greatest},
      {"min", 1, 0, 1, least},
      {"abs", 1, 0, 0, absolute},
      {"mod", 2, 0, 0, modulo},
      {"builtin-mod", 2, 0, 0, modulo},
      {"floor", 1, 1, 0, floor_of},
      {"ceiling", 1, 1, 0, ceiling},
      {"round", 1, 1, 0, round_of},
      {"truncate", 1, 1, 0, truncate_of},
      {"float", 1, 0, 0, to_float},
      {"sqrt", 1, 0, 0, square_root},
      {"expt", 2, 0, 0, expt},
      {"random", 0, 1, 0, random_number},
      {"logand", 0, 0, 1, logand},
      {"logior", 0, 0, 1, logior},
      {"logxor", 0, 0, 1, logxor},
      {"lognot", 1, 0, 0, lognot},
      {"ash", 2, 0, 0, ash},
      {"string-to-number", 1, 1, 0, string_to_number},
      {"upcase", 1, 0, 0, upcase},
      {"downcase", 1, 0, 0, downcase},
      {"capitalize", 1, 0, 0, capitalize},
      {"upcase-initials", 1, 0, 0, upcase_initials},
      {"string=", 2, 0, 0, string_equal},
      {"string-equal", 2, 0, 0, string_equal},
      {"string<", 2, 0, 0, string_lessp},
      {"string-lessp", 2, 0, 0, string_lessp},
      {"string>", 2, 0, 0, string_greaterp},
      {"string-greaterp", 2, 0, 0, string_greaterp},
      {"char-to-string", 1, 0, 0, char_to_string},
      {"string-to-char", 1, 0, 0, string_to_char},
      {"string-prefix-p", 2, 1, 0, prefix_p},
      {"string-suffix-p", 2, 1, 0, suffix_p},
      {"string-empty-p", 1, 0, 0, string_empty_p},
      {"string-search", 2, 1, 0, string_search},
      {"string-replace", 3, 0, 0, string_replace},
      {"string-trim", 1, 2, 0, string_trim},
      {"string-trim-left", 1, 1, 0, string_trim_left},
      {"regexp-quote", 1, 0, 0, regexp_quote},
      {"getenv", 1, 0, 0, environment_variable},
      {"buffer--edit-serial", 0, 0, 0, edit_serial},
      {"process--getenv", 1, 0, 0, environment_variable},
      {"process--own-environment", 0, 0, 0, environment_variables},
      {"file-name-nondirectory", 1, 0, 0, file_name_nondirectory},
      {"file-name-extension", 1, 1, 0, file_name_extension},
      {"file-name-sans-extension", 1, 0, 0, file_name_sans_extension},
      {"file-name-base", 1, 0, 0, file_name_base},
  };
  for (size_t i = 0; i < sizeof(functions) / sizeof(*functions); i++)
    lisp_c_define_gsubr(functions[i].name, functions[i].required,
                        functions[i].optional, functions[i].rest,
                        functions[i].function);
}
