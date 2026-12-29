/* Prefix arguments, as in simple.el and callint.c of Emacs.
 *
 * C-u and its like only prepare the argument of the command after them, so
 * there are two: `prefix-arg' becomes `current-prefix-arg' when that starts. */
#include "prefix_arg.h"
#include "buffer.h"
#include "edit.h"
#include "minibuf.h"
#include <limits.h>
#include <string.h>

static PrefixArg current, next;

static Lisp repeat_list(int value) {
  Lisp number = lisp_from_int(value);
  Lisp list = lisp_cons(number, LISP_NIL);
  lisp_drop(&number);
  return list;
}

Lisp prefix_arg_to_lisp(PrefixArg argument) {
  switch (argument.kind) {
  case PREFIX_REPEAT:
    return repeat_list(argument.value);
  case PREFIX_MINUS:
    return lisp_symbol("-");
  case PREFIX_NUMBER:
    return lisp_from_int(argument.value);
  default:
    return lisp_own(LISP_NIL);
  }
}

bool prefix_arg_from_lisp(Lisp value, PrefixArg *argument) {
  *argument = (PrefixArg){0};
  if (!value || lisp_nil_p(value) || lisp_is_false(value))
    return true;
  if (lisp_is_integer(value)) {
    *argument = (PrefixArg){PREFIX_NUMBER, lisp_to_int(value)};
    return true;
  }
  if (lisp_is_symbol(value) && strcmp(lisp_symbol_name(value), "-") == 0) {
    *argument = (PrefixArg){PREFIX_MINUS, -1};
    return true;
  }
  if (lisp_is_cons(value) && lisp_is_integer(lisp_car_borrowed(value))) {
    *argument =
        (PrefixArg){PREFIX_REPEAT, lisp_to_int(lisp_car_borrowed(value))};
    return true;
  }
  return false;
}

static bool same(PrefixArg a, PrefixArg b) {
  return a.kind == b.kind && (a.kind == PREFIX_NONE || a.value == b.value);
}

/* Nearly every command has no argument: only tell Lisp of changes. */
static void assign(PrefixArg *place, PrefixArg argument) {
  static LispBindingCache current_binding, next_binding;
  if (same(*place, argument))
    return;
  *place = argument;
  if (place == &current)
    lisp_c_define_cached(&current_binding, "current-prefix-arg",
                         prefix_arg_to_lisp(argument));
  else
    lisp_c_define_cached(&next_binding, "prefix-arg",
                         prefix_arg_to_lisp(argument));
}

void prefix_arg_variable_changed(Lisp symbol, Lisp value) {
  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  if (!name)
    return;
  PrefixArg *place = strcmp(name, "prefix-arg") == 0           ? &next
                     : strcmp(name, "current-prefix-arg") == 0 ? &current
                                                               : NULL;
  if (place)
    (void)prefix_arg_from_lisp(value, place);
}

PrefixArg prefix_arg(void) { return current; }
PrefixArg prefix_arg_prepared(void) { return next; }
void prefix_arg_prepare(PrefixArg argument) { assign(&next, argument); }
void prefix_arg_set(PrefixArg argument) { assign(&current, argument); }
int get_prefix_arg(void) { return current.kind ? current.value : 1; }
void clear_prefix_arg(void) { assign(&current, (PrefixArg){0}); }
bool prefix_arg_is_set(void) { return current.kind != PREFIX_NONE; }
bool prefix_arg_is_number(void) { return current.kind == PREFIX_NUMBER; }

void set_prefix_arg(int value) {
  assign(&current, (PrefixArg){PREFIX_NUMBER, value});
}

/* While an argument is typed, digits and `-' continue it. */
static KeyChordMap *argument_map(void) {
  static KeyChordMap *map;
  if (map)
    return map;
  map = make_sparse_keymap();
  static const char *const digits[] = {"0", "1", "2", "3", "4",
                                       "5", "6", "7", "8", "9"};
  for (size_t i = 0; map && i < sizeof(digits) / sizeof(*digits); i++)
    bind_command_in_map(map, digits[i], "digit-argument");
  if (map) {
    bind_command_in_map(map, "-", "negative-argument");
    bind_command_in_map(map, "C-u", "universal-argument");
  }
  return map;
}

static bool map_active(void) {
  KeyChordMap *active = keymap_get_overriding();
  return active && active == argument_map();
}

static void build(PrefixArg argument) {
  assign(&next, argument);
  if (!map_active())
    keymap_set_overriding(argument_map());
  if (argument.kind == PREFIX_NUMBER)
    message("C-u %d-", argument.value);
  else if (argument.kind == PREFIX_MINUS)
    message("C-u - -");
  else
    message(argument.value == 4 ? "C-u-" : "C-u (%d)-", argument.value);
}

void prefix_arg_begin_command(const char *command) {
  assign(&current, next);
  assign(&next, (PrefixArg){0});
  bool builds = command && (strcmp(command, "digit-argument") == 0 ||
                            strcmp(command, "negative-argument") == 0 ||
                            strcmp(command, "universal-argument") == 0);
  if (!builds && keymap_get_overriding() && map_active())
    keymap_clear_overriding();
}

void prefix_arg_end_command(void) { clear_prefix_arg(); }

void universal_argument(void) {
  switch (current.kind) {
  case PREFIX_NONE:
    build((PrefixArg){PREFIX_REPEAT, 4});
    break;
  case PREFIX_REPEAT:
    build((PrefixArg){PREFIX_REPEAT, current.value <= INT_MAX / 4
                                         ? current.value * 4
                                         : current.value});
    break;
  case PREFIX_MINUS:
    build((PrefixArg){PREFIX_REPEAT, -4});
    break;
  case PREFIX_NUMBER: /* It is complete: digits are text again. */
    assign(&next, current);
    if (map_active())
      keymap_clear_overriding();
    break;
  }
}

void negative_argument(void) {
  /* After a number `-' is text, but C-- negates it. */
  if (current.kind == PREFIX_NUMBER && last_notation &&
      strcmp(last_notation, "-") == 0) {
    if (map_active())
      keymap_clear_overriding();
    self_insert_command();
  } else if (current.kind == PREFIX_NUMBER) {
    build((PrefixArg){PREFIX_NUMBER, -current.value});
  } else if (current.kind == PREFIX_MINUS) {
    assign(&next, (PrefixArg){0});
  } else {
    build((PrefixArg){PREFIX_MINUS, -1});
  }
}

void digit_argument(const char *notation) {
  const char *digit = notation ? strpbrk(notation, "0123456789") : NULL;
  if (!digit)
    return;
  int number = *digit - '0';
  if (current.kind == PREFIX_MINUS) {
    if (number == 0)
      build(current);
    else
      build((PrefixArg){PREFIX_NUMBER, -number});
    return;
  }
  if (current.kind == PREFIX_NUMBER) {
    long long grown = current.value * 10LL +
                      (current.value < 0 ? -number : number);
    number = grown > INT_MAX || grown < -INT_MAX ? current.value : (int)grown;
  }
  build((PrefixArg){PREFIX_NUMBER, number});
}
