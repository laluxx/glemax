/* Balanced expressions, after scan_lists in Emacs's syntax.c, and the commands
 * that move over them. */
#include "sexp.h"
#include "syntax.h"
#include "edit.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "narrow.h"
#include "marks.h"
#include "prefix_arg.h"
#include "rope.h"
#include <stdlib.h>
#include <string.h>
#include <wctype.h>

/// Scanning

typedef struct {
  const Syntax *syntax;
  size_t from, last_good;
  int64_t depth, least;
  bool sexps;
} Scanner;

static ScanStatus next(Scanner *s) {
  const Syntax *syntax = s->syntax;
  while (s->from < syntax->end) {
    uint32_t c = syntax_at(syntax, s->from);
    Class class = syntax_class(syntax, c);
    bool atom = !s->depth && s->sexps;
    if (s->depth == s->least)
      s->last_good = s->from;
    bool block = syntax_block_comment_at(syntax, s->from);
    if (block || syntax_line_comment_at(syntax, s->from)) {
      size_t end = syntax_comment_end(syntax, s->from, block);
      if (!end) {
        s->from = syntax->end;
        return s->depth ? SCAN_UNBALANCED : SCAN_NOTHING;
      }
      s->from = end;
      continue;
    }
    size_t character = syntax_character_at(syntax, s->from);
    if (character) {
      s->from += character;
      if (atom)
        return SCAN_FOUND;
      continue;
    }
    s->from++;
    switch (class) {
    case ESCAPE:
      if (s->from >= syntax->end)
        return SCAN_UNBALANCED;
      s->from++;
      [[fallthrough]];
    case WORD:
      if (!atom)
        break;
      while (s->from < syntax->end) {
        class = syntax_class(syntax, syntax_at(syntax, s->from));
        if (class == ESCAPE) {
          if (++s->from >= syntax->end)
            return SCAN_UNBALANCED;
        } else if (class != WORD && class != PREFIX)
          break;
        s->from++;
      }
      return SCAN_FOUND;
    case OPEN:
      if (!++s->depth)
        return SCAN_FOUND;
      break;
    case CLOSE:
      if (!--s->depth)
        return SCAN_FOUND;
      if (s->depth < s->least)
        return SCAN_ENDS;
      break;
    case STRING: {
      size_t end = syntax_string_end(syntax, s->from - 1);
      if (!end) {
        s->from = syntax->end;
        return SCAN_UNBALANCED;
      }
      s->from = end;
      if (atom)
        return SCAN_FOUND;
      break;
    }
    default:
      break;
    }
  }
  return s->depth ? SCAN_UNBALANCED : SCAN_NOTHING;
}

static ScanStatus previous(Scanner *s) {
  const Syntax *syntax = s->syntax;
  while (s->from > syntax->start) {
    size_t here = --s->from;
    uint32_t c = syntax_at(syntax, here);
    Class class = syntax_class(syntax, c);
    bool atom = !s->depth && s->sexps;
    if (s->depth == s->least)
      s->last_good = here;
    if (syntax->language == C_LIKE && c == '/' && syntax_at(syntax, here - 1) == '*') {
      size_t start = syntax_block_comment_start(syntax, here - 1);
      if (start != SIZE_MAX) {
        s->from = start;
        continue;
      }
    }
    if (class == LINE_END) {
      size_t start = syntax_line_comment_start(syntax, here);
      if (start != SIZE_MAX)
        s->from = start;
      continue;
    }
    if (c == '\'') {
      size_t length = here >= syntax->start + 2 && syntax_character_at(syntax, here - 2)
                          ? 3
                      : here >= syntax->start + 3 &&
                              syntax_character_at(syntax, here - 3) == 4
                          ? 4
                          : 0;
      if (length) {
        s->from = here + 1 - length;
        if (atom)
          return SCAN_FOUND;
        continue;
      }
    }
    if (syntax_quoted(syntax, here)) {
      s->from--;
      class = WORD;
    } else if (class == PREFIX)
      continue;
    switch (class) {
    case WORD:
    case ESCAPE:
      if (!atom)
        break;
      while (s->from > syntax->start) {
        if (syntax_quoted(syntax, s->from - 1)) {
          s->from -= 2;
          continue;
        }
        class = syntax_class(syntax, syntax_at(syntax, s->from - 1));
        if (class != WORD && class != PREFIX)
          break;
        s->from--;
      }
      return SCAN_FOUND;
    case CLOSE:
      if (!++s->depth)
        return SCAN_FOUND;
      break;
    case OPEN:
      if (!--s->depth)
        return SCAN_FOUND;
      if (s->depth < s->least)
        return SCAN_ENDS;
      break;
    case STRING:
      do {
        if (s->from <= syntax->start)
          return SCAN_UNBALANCED;
        s->from--;
      } while (syntax_at(syntax, s->from) != c || syntax_quoted(syntax, s->from));
      if (atom)
        return SCAN_FOUND;
      break;
    default:
      break;
    }
  }
  return s->depth ? SCAN_UNBALANCED : SCAN_NOTHING;
}

Scan scan_lists(Buffer *buffer, size_t from, int64_t count, int64_t depth,
                bool sexps) {
  Syntax syntax = syntax_of(buffer);
  from = from < syntax.start ? syntax.start : from > syntax.end ? syntax.end : from;
  Scanner scanner = {.syntax = &syntax,
                     .from = from,
                     .last_good = from,
                     .depth = depth,
                     .least = depth < 0 ? depth : 0,
                     .sexps = sexps};
  ScanStatus status = SCAN_FOUND;
  bool backward = count < 0;
  for (; count && status == SCAN_FOUND; count += backward ? 1 : -1)
    status = backward ? previous(&scanner) : next(&scanner);
  bool forward_error = !backward && status == SCAN_ENDS;
  return (Scan){status, scanner.from,
                forward_error ? scanner.from - 1 : scanner.last_good,
                scanner.from};
}

/* Back over the prefixes of the sexp at POSITION. */
static size_t skip_prefixes(Buffer *buffer, size_t position) {
  Syntax syntax = syntax_of(buffer);
  while (position > syntax.start && !syntax_quoted(&syntax, position - 1)) {
    uint32_t c = syntax_at(&syntax, position - 1);
    if (syntax_class(&syntax, c) != PREFIX &&
        !(syntax.language == LISP_LIKE && c == '@'))
      break;
    position--;
  }
  return position;
}

/// Commands

static bool given(Lisp value) {
  return value && !LISP_UNBOUND_P(value) && !lisp_nil_p(value);
}

static int64_t argument(const char *who, Lisp value) {
  if (!given(value))
    return get_prefix_arg();
  if (!lisp_is_int(value))
    lisp_wrong_type_arg(who, 1, value);
  return lisp_c_int(value);
}

/* As from Lisp if there was an argument, else as from a key. */
static void fail(const Scan *scan, bool interactive, const char *text) {
  if (interactive)
    lisp_throw("user-error", lisp_list_1(lisp_string(text)));
  lisp_throw("scan-error",
             lisp_list_3(lisp_string(scan->status == SCAN_ENDS
                                         ? "Containing expression ends "
                                           "prematurely"
                                         : "Unbalanced parentheses"),
                         lisp_from_size_t(scan->start),
                         lisp_from_size_t(scan->end)));
}

static Lisp scanned(const Scan *scan) {
  if (scan->status == SCAN_FOUND)
    return lisp_from_size_t(scan->position);
  if (scan->status != SCAN_NOTHING)
    fail(scan, false, NULL);
  return LISP_NIL;
}

static Lisp lisp_scan_lists(Lisp from, Lisp count, Lisp depth) {
  if (!lisp_is_int(from) || !lisp_is_int(count) || !lisp_is_int(depth))
    lisp_wrong_type_arg("scan-lists", 1, from);
  Scan scan = scan_lists(current_buffer, (size_t)lisp_c_int(from),
                         lisp_c_int(count), lisp_c_int(depth), false);
  return scanned(&scan);
}

static Lisp lisp_scan_sexps(Lisp from, Lisp count) {
  if (!lisp_is_int(from) || !lisp_is_int(count))
    lisp_wrong_type_arg("scan-sexps", 1, from);
  Scan scan = scan_lists(current_buffer, (size_t)lisp_c_int(from),
                         lisp_c_int(count), 0, true);
  return scanned(&scan);
}

/* Where COUNT sexps or lists from FROM end; signals if they don't. */
static size_t over(size_t from, int64_t count, bool sexps, bool interactive) {
  Scan scan = scan_lists(current_buffer, from, count, 0, sexps);
  if (scan.status == SCAN_FOUND)
    return sexps && count < 0 ? skip_prefixes(current_buffer, scan.position)
                              : scan.position;
  if (scan.status != SCAN_NOTHING)
    fail(&scan, interactive,
         sexps ? count > 0 ? "No next sexp" : "No previous sexp"
               : count > 0 ? "No next group" : "No previous group");
  return count > 0 ? buffer_end(current_buffer) : buffer_begin(current_buffer);
}

static Lisp forward_sexp(Lisp arg) {
  int64_t n = argument("forward-sexp", arg);
  set_point(over(current_buffer->pt, n, true, !given(arg)));
  return LISP_NIL;
}

static Lisp backward_sexp(Lisp arg) {
  int64_t n = argument("backward-sexp", arg);
  set_point(over(current_buffer->pt, -n, true, !given(arg)));
  return LISP_NIL;
}

static Lisp forward_list(Lisp arg) {
  int64_t n = argument("forward-list", arg);
  set_point(over(current_buffer->pt, n, false, !given(arg)));
  return LISP_NIL;
}

static Lisp backward_list(Lisp arg) {
  int64_t n = argument("backward-list", arg);
  set_point(over(current_buffer->pt, -n, false, !given(arg)));
  return LISP_NIL;
}

/* Through COUNT levels of lists, of which DEPTH is the direction. */
static void through(int64_t count, int64_t depth, bool interactive) {
  int step = count < 0 ? -1 : 1;
  for (; count; count -= step) {
    Scan scan = scan_lists(current_buffer, current_buffer->pt, step,
                           depth, false);
    if (scan.status == SCAN_FOUND)
      set_point(scan.position);
    else if (scan.status == SCAN_NOTHING)
      set_point(step > 0 ? buffer_end(current_buffer)
                         : buffer_begin(current_buffer));
    else
      fail(&scan, interactive,
           depth < 0 ? "At bottom level" : "At top level");
  }
}

static Lisp down_list(Lisp arg) {
  int64_t n = argument("down-list", arg);
  through(n, -1, !given(arg));
  return LISP_NIL;
}

static Lisp up_list(Lisp arg) {
  int64_t n = argument("up-list", arg);
  through(n, 1, !given(arg));
  return LISP_NIL;
}

static Lisp backward_up_list(Lisp arg) {
  int64_t n = argument("backward-up-list", arg);
  through(-n, 1, !given(arg));
  return LISP_NIL;
}

static Lisp kill_sexp(Lisp arg) {
  int64_t n = argument("kill-sexp", arg);
  size_t start = current_buffer->pt;
  kill_region_range(start, over(start, n, true, !given(arg)));
  return LISP_NIL;
}

static Lisp backward_kill_sexp(Lisp arg) {
  int64_t n = argument("backward-kill-sexp", arg);
  size_t start = current_buffer->pt;
  kill_region_range(start, over(start, -n, true, !given(arg)));
  return LISP_NIL;
}

static Lisp mark_sexp(Lisp arg) {
  Region *region = &current_buffer->region;
  bool extend = region->active && lisp_is_proc_named(last_command, "mark-sexp");
  bool counted = given(arg) || prefix_arg_is_set();
  int64_t n = counted ? argument("mark-sexp", arg) : 1;
  if (extend && !counted && (size_t)region->mark < current_buffer->pt)
    n = -1;
  size_t from = extend ? (size_t)region->mark : current_buffer->pt;
  size_t mark = over(from, n, true, !given(arg));
  if (!extend)
    push_mark(current_buffer->pt, true, false);
  region->mark = (ssize_t)mark;
  region->active = true;
  return LISP_NIL;
}

/* The character that stands for the class of C in a syntax description. */
static char designator(const Syntax *syntax, uint32_t c) {
  if (c == ' ' || c == '\t' || c == '\r' || c == '\f')
    return ' ';
  switch (syntax_class(syntax, c)) {
  case WORD:
    return iswalnum((wint_t)c) || c == '%' || c == '$' ? 'w' : '_';
  case PREFIX:
    return '\'';
  case OPEN:
    return '(';
  case CLOSE:
    return ')';
  case STRING:
    return '"';
  case ESCAPE:
    return '\\';
  case COMMENT:
    return '<';
  case LINE_END:
    return syntax->language == STANDARD ? ' ' : '>';
  case PUNCTUATION:
    break;
  }
  return '.';
}

void syntax_designators(Buffer *buffer, char table[128]) {
  Syntax syntax = syntax_of(buffer);
  for (uint32_t c = 0; c < 128; c++)
    table[c] = designator(&syntax, c);
}

static Lisp skip_syntax(const char *who, Lisp classes, Lisp limit,
                        int direction) {
  if (!lisp_is_string(classes))
    lisp_wrong_type_arg(who, 1, classes);
  const char *wanted = lisp_c_string(classes);
  bool inverted = *wanted == '^';
  if (inverted)
    wanted++;
  Syntax syntax = syntax_of(current_buffer);
  size_t start = current_buffer->pt, position = start;
  if (limit && !LISP_UNBOUND_P(limit) && lisp_is_int(limit)) {
    size_t bound = (size_t)lisp_c_int(limit);
    if (direction > 0 && bound < syntax.end)
      syntax.end = bound;
    if (direction < 0 && bound > syntax.start)
      syntax.start = bound;
  }
  while (direction > 0 ? position < syntax.end : position > syntax.start) {
    uint32_t c = syntax_at(&syntax, direction > 0 ? position : position - 1);
    if (!strchr(wanted, designator(&syntax, c)) != inverted)
      break;
    position += (size_t)direction;
  }
  set_point(position);
  return lisp_from_int((int64_t)position - (int64_t)start);
}

static Lisp skip_syntax_forward(Lisp classes, Lisp limit) {
  return skip_syntax("skip-syntax-forward", classes, limit, 1);
}

static Lisp skip_syntax_backward(Lisp classes, Lisp limit) {
  return skip_syntax("skip-syntax-backward", classes, limit, -1);
}

static Lisp char_syntax(Lisp character) {
  Syntax syntax = syntax_of(current_buffer);
  return lisp_from_int(designator(&syntax, (uint32_t)lisp_c_int(character)));
}

void init_sexp_bindings(void) {
  lisp_c_define_gsubr("skip-syntax-forward", 1, 1, 0, skip_syntax_forward);
  lisp_c_define_gsubr("skip-syntax-backward", 1, 1, 0, skip_syntax_backward);
  lisp_c_define_gsubr("char-syntax", 1, 0, 0, char_syntax);
  static const struct {
    const char *name;
    Lisp (*function)(Lisp);
    const char *documentation;
  } commands[] = {
      {"forward-sexp", forward_sexp,
       "Move forward across one balanced expression (sexp).\n"
       "With ARG, do it that many times.  Negative arg -N means move backward "
       "across N balanced expressions."},
      {"backward-sexp", backward_sexp,
       "Move backward across one balanced expression (sexp).\n"
       "With ARG, do it that many times.  Negative arg -N means move forward "
       "across N balanced expressions."},
      {"forward-list", forward_list,
       "Move forward across one balanced group of parentheses.\n"
       "With ARG, do it that many times.  Negative arg -N means move backward "
       "across N groups of parentheses."},
      {"backward-list", backward_list,
       "Move backward across one balanced group of parentheses.\n"
       "With ARG, do it that many times.  Negative arg -N means move forward "
       "across N groups of parentheses."},
      {"down-list", down_list,
       "Move forward down one level of parentheses.\n"
       "With ARG, do this that many times.  A negative argument means move "
       "backward but still go down a level."},
      {"up-list", up_list,
       "Move forward out of one level of parentheses.\n"
       "With ARG, do this that many times.  A negative argument means move "
       "backward but still to a less deep spot."},
      {"backward-up-list", backward_up_list,
       "Move backward out of one level of parentheses.\n"
       "With ARG, do this that many times.  A negative argument means move "
       "forward but still to a less deep spot."},
      {"kill-sexp", kill_sexp,
       "Kill the sexp (balanced expression) following point.\n"
       "With ARG, kill that many sexps after point.  Negative arg -N means "
       "kill N sexps before point."},
      {"backward-kill-sexp", backward_kill_sexp,
       "Kill the sexp (balanced expression) preceding point.\n"
       "With ARG, kill that many sexps before point.  Negative arg -N means "
       "kill N sexps after point."},
      {"mark-sexp", mark_sexp,
       "Set mark ARG sexps from point.\n"
       "The place mark goes is the same place \\[forward-sexp] would move to "
       "with the same argument.  If this command is repeated, or the mark is "
       "active, it marks the next ARG sexps after the ones already marked."},
  };
  lisp_c_define_gsubr("scan-lists", 3, 0, 0, lisp_scan_lists);
  lisp_c_define_gsubr("scan-sexps", 2, 0, 0, lisp_scan_sexps);
  for (size_t i = 0; i < sizeof(commands) / sizeof(*commands); i++) {
    lisp_c_define_gsubr(commands[i].name, 0, 1, 0, commands[i].function);
    finish_command(commands[i].name, "", commands[i].documentation);
  }
}
