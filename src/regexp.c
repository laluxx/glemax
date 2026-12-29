/* A backtracking matcher for Emacs regular expressions.
 *
 * A pattern becomes a little program.  Its jumps are relative, so that a
 * repeated piece can be copied or have instructions put before it. */
#include "regexp.h"
#include "edit.h"
#include "rope.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <wctype.h>

typedef enum {
  OP_MATCH,
  OP_CHAR,   /* The character X */
  OP_ANY,    /* All but a newline */
  OP_SET,    /* One in the set X */
  OP_REPEAT, /* The one-character instruction after it, at least X times */
  OP_SPLIT,  /* Continue X ahead, or Y ahead if that fails */
  OP_JUMP,   /* X ahead */
  OP_SAVE,   /* Position into slot X */
  OP_ADVANCED, /* Leave the loop if the position is still that in slot X */
  OP_BACKREF,  /* The text of group X again */
  OP_LINE_START,
  OP_LINE_END,
  OP_TEXT_START,
  OP_TEXT_END,
  OP_POINT,
  OP_WORD_BOUNDARY,
  OP_NOT_WORD_BOUNDARY,
  OP_WORD_START,
  OP_WORD_END,
  OP_SYMBOL_START,
  OP_SYMBOL_END,
} Op;

typedef struct {
  Op op;
  int x, y;
} Instruction;

typedef enum {
  CLASS_ALPHA = 1 << 0,
  CLASS_DIGIT = 1 << 1,
  CLASS_ALNUM = 1 << 2,
  CLASS_SPACE = 1 << 3,
  CLASS_UPPER = 1 << 4,
  CLASS_LOWER = 1 << 5,
  CLASS_PUNCT = 1 << 6,
  CLASS_XDIGIT = 1 << 7,
  CLASS_CNTRL = 1 << 8,
  CLASS_BLANK = 1 << 9,
  CLASS_WORD = 1 << 10,
  CLASS_GRAPH = 1 << 11,
  CLASS_PRINT = 1 << 12,
  CLASS_ASCII = 1 << 13,
  CLASS_NONASCII = 1 << 14,
} Class;

typedef struct {
  uint32_t ascii[4];
  struct {
    uint32_t from, to;
  } *ranges;
  int range_count;
  int classes;
  bool negated;
} Set;

struct Regexp {
  char *pattern;
  size_t pattern_length;
  bool fold, literal;
  bool syntactic;          /* Depends on the syntax table */
  unsigned syntax_version; /* The one it was compiled with */
  Instruction *code;
  int size, capacity;
  Set *sets;
  int set_count;
  int groups;     /* The highest group number, 0 for just the whole match */
  int slot_count; /* Two for each group, then one for each loop */
  bool first[256];
  bool first_known; /* A match begins with a byte in FIRST */
  int only_first;   /* The single one, or -1 */
};

/// Characters

static uint32_t fold_character(uint32_t c) {
  if (c < 128)
    return c >= 'A' && c <= 'Z' ? c + 32 : c;
  return (uint32_t)towlower((wint_t)c);
}

/* What \s calls the syntax of each ASCII character. */
static char syntax_table[128];
static unsigned syntax_version;

void regexp_set_syntax(const char table[128]) {
  if (memcmp(syntax_table, table, sizeof syntax_table) == 0)
    return;
  memcpy(syntax_table, table, sizeof syntax_table);
  syntax_version++;
}

static bool symbol_character(uint32_t c) {
  return isWordChar(c) ||
         (c < 128 && (syntax_table[c] == '_' || syntax_table[c] == 'w'));
}

static bool in_classes(uint32_t c, int classes) {
  wint_t w = (wint_t)c;
  return (classes & CLASS_ALPHA && iswalpha(w)) ||
         (classes & CLASS_DIGIT && c >= '0' && c <= '9') ||
         (classes & CLASS_ALNUM && iswalnum(w)) ||
         (classes & CLASS_SPACE &&
          (c == ' ' || (c >= '\t' && c <= '\r') || c == 0xA0)) ||
         (classes & CLASS_UPPER && iswupper(w)) ||
         (classes & CLASS_LOWER && iswlower(w)) ||
         (classes & CLASS_PUNCT &&
          (c < 128 ? iswpunct(w) : !isWordChar(c))) ||
         (classes & CLASS_XDIGIT && c < 128 && iswxdigit(w)) ||
         (classes & CLASS_CNTRL && (c < 32 || c == 127)) ||
         (classes & CLASS_BLANK && (c == ' ' || c == '\t' || c == 0xA0)) ||
         (classes & CLASS_WORD && isWordChar(c)) ||
         (classes & CLASS_GRAPH && iswgraph(w)) ||
         (classes & CLASS_PRINT && iswprint(w)) ||
         (classes & CLASS_ASCII && c < 128) ||
         (classes & CLASS_NONASCII && c >= 128);
}

static bool in_ranges(const Set *set, uint32_t c) {
  if (c < 128)
    return set->ascii[c / 32] >> (c % 32) & 1;
  for (int i = 0; i < set->range_count; i++)
    if (c >= set->ranges[i].from && c <= set->ranges[i].to)
      return true;
  return false;
}

static bool in_set(const Set *set, uint32_t c, bool fold) {
  bool in = in_ranges(set, c) || in_classes(c, set->classes);
  if (!in && fold) {
    uint32_t lower = fold_character(c);
    uint32_t upper = (uint32_t)towupper((wint_t)c);
    in = in_ranges(set, lower) || in_ranges(set, upper) ||
         in_classes(lower, set->classes) || in_classes(upper, set->classes);
  }
  return in != set->negated;
}

static void set_add(Set *set, uint32_t from, uint32_t to) {
  for (uint32_t c = from; c <= to && c < 128; c++)
    set->ascii[c / 32] |= 1u << (c % 32);
  if (to < 128)
    return;
  set->ranges = realloc(set->ranges, (size_t)(set->range_count + 1) *
                                         sizeof(*set->ranges));
  set->ranges[set->range_count].from = from;
  set->ranges[set->range_count++].to = to;
}

/// Compiling

typedef struct {
  Regexp *regexp;
  const char *at, *end;
  const char *error;
  int next_group, loops, depth;
} Compiler;

static int emit(Compiler *c, Op op, int x, int y) {
  Regexp *r = c->regexp;
  if (r->size == r->capacity) {
    r->capacity = r->capacity ? r->capacity * 2 : 32;
    r->code = realloc(r->code, (size_t)r->capacity * sizeof(*r->code));
  }
  if (r->size > 100000)
    c->error = "Regular expression too big";
  r->code[r->size] = (Instruction){op, x, y};
  return r->size++;
}

/* Put an instruction at AT, before what is there. */
static void emit_before(Compiler *c, int at, Op op, int x, int y) {
  Regexp *r = c->regexp;
  emit(c, op, x, y);
  memmove(r->code + at + 1, r->code + at,
          (size_t)(r->size - at - 1) * sizeof(*r->code));
  r->code[at] = (Instruction){op, x, y};
}

static uint32_t next_character(Compiler *c) {
  size_t width = 1;
  uint32_t character = utf8_decode(c->at, (size_t)(c->end - c->at), &width);
  c->at += width ? width : 1;
  return character;
}

static bool looking_at(const Compiler *c, const char *text) {
  size_t length = strlen(text);
  return (size_t)(c->end - c->at) >= length &&
         memcmp(c->at, text, length) == 0;
}

static int new_set(Compiler *c) {
  Regexp *r = c->regexp;
  r->sets = realloc(r->sets, (size_t)(r->set_count + 1) * sizeof(*r->sets));
  r->sets[r->set_count] = (Set){0};
  return r->set_count++;
}

static void compile_class(Compiler *c, int classes, bool negated) {
  int set = new_set(c);
  c->regexp->sets[set].classes = classes;
  c->regexp->sets[set].negated = negated;
  emit(c, OP_SET, set, 0);
}

static bool class_named(Compiler *c, int *classes) {
  static const struct {
    const char *name;
    int class;
  } names[] = {
      {"[:alpha:]", CLASS_ALPHA},   {"[:digit:]", CLASS_DIGIT},
      {"[:alnum:]", CLASS_ALNUM},   {"[:space:]", CLASS_SPACE},
      {"[:upper:]", CLASS_UPPER},   {"[:lower:]", CLASS_LOWER},
      {"[:punct:]", CLASS_PUNCT},   {"[:xdigit:]", CLASS_XDIGIT},
      {"[:cntrl:]", CLASS_CNTRL},   {"[:blank:]", CLASS_BLANK},
      {"[:word:]", CLASS_WORD},     {"[:graph:]", CLASS_GRAPH},
      {"[:print:]", CLASS_PRINT},   {"[:ascii:]", CLASS_ASCII},
      {"[:nonascii:]", CLASS_NONASCII}, {"[:multibyte:]", CLASS_NONASCII},
      {"[:unibyte:]", CLASS_ASCII},
  };
  for (size_t i = 0; i < sizeof(names) / sizeof(*names); i++)
    if (looking_at(c, names[i].name)) {
      *classes |= names[i].class;
      c->at += strlen(names[i].name);
      return true;
    }
  return false;
}

/* The rest of [...] */
static void compile_set(Compiler *c) {
  int index = new_set(c);
  Set *set = &c->regexp->sets[index];
  if (c->at < c->end && *c->at == '^') {
    set->negated = true;
    c->at++;
  }
  for (bool first = true;; first = false) {
    if (c->at >= c->end) {
      c->error = "Unmatched [ or [^";
      return;
    }
    if (*c->at == ']' && !first)
      break;
    if (looking_at(c, "[:")) {
      if (class_named(c, &set->classes))
        continue;
      const char *end = strstr(c->at, ":]");
      if (end && end < c->end) {
        c->error = "Invalid character class name";
        return;
      }
    }
    uint32_t from = next_character(c), to = from;
    if (c->end - c->at >= 2 && *c->at == '-' && c->at[1] != ']') {
      c->at++;
      to = next_character(c);
    }
    if (from <= to)
      set_add(set, from, to);
  }
  c->at++;
  emit(c, OP_SET, index, 0);
}

static void compile_alternatives(Compiler *c);

static void compile_group(Compiler *c) {
  int number = -1;
  if (looking_at(c, "?")) {
    c->at++;
    int explicit = 0;
    while (c->at < c->end && *c->at >= '0' && *c->at <= '9' && explicit < 1000)
      explicit = explicit * 10 + (*c->at++ - '0');
    if (!looking_at(c, ":")) {
      c->error = "Invalid regular expression";
      return;
    }
    c->at++;
    if (explicit)
      number = explicit;
  } else
    number = c->next_group;
  if (number >= REGEXP_GROUPS) {
    c->error = "Too many groups in regular expression";
    return;
  }
  if (number >= c->next_group)
    c->next_group = number + 1;
  if (number > 0) {
    if (number > c->regexp->groups)
      c->regexp->groups = number;
    emit(c, OP_SAVE, number * 2, 0);
  }
  if (++c->depth > 200) {
    c->error = "Regular expression too big";
    return;
  }
  compile_alternatives(c);
  c->depth--;
  if (c->error)
    return;
  if (!looking_at(c, "\\)")) {
    c->error = "Unmatched ( or \\(";
    return;
  }
  c->at += 2;
  if (number > 0)
    emit(c, OP_SAVE, number * 2 + 1, 0);
}

static void compile_syntax(Compiler *c, bool negated) {
  if (c->at >= c->end) {
    c->error = "Premature end of regular expression";
    return;
  }
  char code = *c->at++;
  if (code == '-')
    code = ' ';
  int set = new_set(c);
  Set *s = &c->regexp->sets[set];
  s->classes = code == 'w' ? CLASS_WORD : 0;
  s->negated = negated;
  c->regexp->syntactic = true;
  for (uint32_t member = 0; member < 128; member++)
    if (syntax_table[member] == code)
      set_add(s, member, member);
  emit(c, OP_SET, set, 0);
}

static bool one_character(const Regexp *r, int start) {
  Op op = r->code[start].op;
  return r->size == start + 1 &&
         (op == OP_CHAR || op == OP_ANY || op == OP_SET);
}

/* Make the code from START on repeat any number of times. */
static void compile_star(Compiler *c, int start, bool greedy) {
  Regexp *r = c->regexp;
  if (greedy && one_character(r, start)) {
    emit_before(c, start, OP_REPEAT, 0, 0);
    return;
  }
  int slot = c->loops++;
  emit_before(c, start, OP_SAVE, -1 - slot, 0);
  int body = r->size - start; /* With that SAVE */
  emit(c, OP_ADVANCED, -1 - slot, 0);
  emit(c, OP_JUMP, -(body + 2), 0);
  int past = body + 3;
  emit_before(c, start, OP_SPLIT, greedy ? 1 : past, greedy ? past : 1);
}

static void compile_optional(Compiler *c, int start, bool greedy) {
  int past = c->regexp->size - start + 1;
  emit_before(c, start, OP_SPLIT, greedy ? 1 : past, greedy ? past : 1);
}

/* Append another copy of the SIZE instructions at START. */
static void copy_code(Compiler *c, int start, int size) {
  for (int i = 0; i < size && !c->error; i++) {
    Instruction copy = c->regexp->code[start + i];
    emit(c, copy.op, copy.x, copy.y);
  }
}

static int read_number(Compiler *c) {
  if (c->at >= c->end || *c->at < '0' || *c->at > '9')
    return -1;
  int number = 0;
  while (c->at < c->end && *c->at >= '0' && *c->at <= '9' && number < 100000)
    number = number * 10 + (*c->at++ - '0');
  return number;
}

/* The rest of \{...\} after the code from START on. */
static void compile_interval(Compiler *c, int start) {
  int least = read_number(c), most = least;
  if (looking_at(c, ",")) {
    c->at++;
    most = read_number(c);
  } else if (least < 0)
    most = 0;
  if (least < 0)
    least = 0;
  if (!looking_at(c, "\\}")) {
    c->error = "Invalid content of \\{\\}";
    return;
  }
  c->at += 2;
  if (least > 65535 || most > 65535 || (most >= 0 && most < least)) {
    c->error = "Invalid content of \\{\\}";
    return;
  }
  Regexp *r = c->regexp;
  int size = r->size - start;
  Instruction *piece = malloc((size_t)(size + 1) * sizeof(*piece));
  memcpy(piece, r->code + start, (size_t)size * sizeof(*piece));
  if (!least)
    r->size = start;
  for (int i = 1; i < least && !c->error; i++)
    copy_code(c, start, size);
  if (most < 0) {
    int again = r->size;
    for (int i = 0; i < size; i++)
      emit(c, piece[i].op, piece[i].x, piece[i].y);
    compile_star(c, again, true);
  } else
    /* Each further one is optional, and so is all that follows it. */
    for (int i = most - least; i > 0 && !c->error; i--) {
      emit(c, OP_SPLIT, 1, i * (size + 1));
      for (int j = 0; j < size; j++)
        emit(c, piece[j].op, piece[j].x, piece[j].y);
    }
  free(piece);
}

static void compile_postfix(Compiler *c, int start) {
  while (!c->error && c->at < c->end) {
    char op = *c->at;
    if (looking_at(c, "\\{")) {
      c->at += 2;
      compile_interval(c, start);
      continue;
    }
    if (op != '*' && op != '+' && op != '?')
      return;
    c->at++;
    bool greedy = !looking_at(c, "?");
    if (!greedy)
      c->at++;
    int size = c->regexp->size - start;
    if (op == '?')
      compile_optional(c, start, greedy);
    else if (op == '*')
      compile_star(c, start, greedy);
    else if (greedy && one_character(c->regexp, start))
      emit_before(c, start, OP_REPEAT, 1, 0);
    else {
      copy_code(c, start, size);
      compile_star(c, start + size, greedy);
    }
  }
}

/* An escape that matches no text, or OP_MATCH if it isn't one. */
static Op assertion(Compiler *c) {
  static const struct {
    const char *text;
    Op op;
  } assertions[] = {
      {"\\`", OP_TEXT_START},     {"\\'", OP_TEXT_END},
      {"\\=", OP_POINT},          {"\\b", OP_WORD_BOUNDARY},
      {"\\B", OP_NOT_WORD_BOUNDARY}, {"\\<", OP_WORD_START},
      {"\\>", OP_WORD_END},       {"\\_<", OP_SYMBOL_START},
      {"\\_>", OP_SYMBOL_END},
  };
  for (size_t i = 0; i < sizeof(assertions) / sizeof(*assertions); i++)
    if (looking_at(c, assertions[i].text)) {
      c->at += strlen(assertions[i].text);
      return assertions[i].op;
    }
  return OP_MATCH;
}

static void compile_sequence(Compiler *c) {
  bool begins = true; /* Where * is ordinary */
  bool anchors = true; /* Where ^ is not: the very first, not in ^^ */
  while (!c->error && c->at < c->end) {
    if (looking_at(c, "\\|") || looking_at(c, "\\)"))
      return;
    int start = c->regexp->size;
    Op op = assertion(c);
    if (op != OP_MATCH) {
      emit(c, op, 0, 0);
      begins = anchors = false;
      continue;
    }
    char byte = *c->at;
    if (byte == '^' && anchors) {
      c->at++;
      anchors = false;
      emit(c, OP_LINE_START, 0, 0);
      continue;
    }
    if (byte == '$' && (c->end - c->at == 1 || memcmp(c->at + 1, "\\)", 2) == 0 ||
                        memcmp(c->at + 1, "\\|", 2) == 0)) {
      c->at++;
      emit(c, OP_LINE_END, 0, 0);
      continue;
    }
    begins = anchors = false;
    if (byte == '.') {
      c->at++;
      emit(c, OP_ANY, 0, 0);
    } else if (byte == '[') {
      c->at++;
      compile_set(c);
    } else if (byte == '\\') {
      c->at++;
      if (c->at >= c->end) {
        c->error = "Trailing backslash";
        return;
      }
      char escape = *c->at;
      if (escape == '(') {
        c->at++;
        compile_group(c);
      } else if (escape == 'w' || escape == 'W') {
        c->at++;
        compile_class(c, CLASS_WORD, escape == 'W');
      } else if (escape == 's' || escape == 'S') {
        c->at++;
        compile_syntax(c, escape == 'S');
      } else if (escape >= '1' && escape <= '9') {
        c->at++;
        if (escape - '0' >= c->next_group) {
          c->error = "Invalid back reference";
          return;
        }
        emit(c, OP_BACKREF, escape - '0', 0);
      } else
        emit(c, OP_CHAR, (int)next_character(c), 0);
    } else
      emit(c, OP_CHAR, (int)next_character(c), 0);
    compile_postfix(c, start);
  }
}

static void compile_alternatives(Compiler *c) {
  int start = c->regexp->size;
  compile_sequence(c);
  if (c->error || !looking_at(c, "\\|"))
    return;
  c->at += 2;
  int first = c->regexp->size - start;
  emit_before(c, start, OP_SPLIT, 1, first + 2);
  int jump = emit(c, OP_JUMP, 0, 0);
  compile_alternatives(c);
  if (!c->error)
    c->regexp->code[jump].x = c->regexp->size - jump;
}

/* Find the bytes a match reached from PC can begin with.  False if it may be
 * empty, or that is not worth knowing. */
static bool find_first(Regexp *r, int pc, bool *seen, int depth) {
  for (;; pc++) {
    if (seen[pc])
      return true;
    seen[pc] = true;
    Instruction *i = &r->code[pc];
    switch (i->op) {
    case OP_CHAR: {
      uint32_t forms[] = {(uint32_t)i->x, (uint32_t)i->x};
      if (r->fold) {
        if (i->x >= 128) { /* Few letters, but odd ones: K has a sign, too */
          for (int byte = 128; byte < 256; byte++)
            r->first[byte] = true;
          r->first['k'] = r->first['K'] = true;
          return true;
        }
        forms[1] = (uint32_t)towupper((wint_t)i->x);
        if (i->x == 'k')
          r->first[0xE2] = true;
        if (i->x == 'i' || i->x == 's')
          r->first[0xC4] = r->first[0xC5] = true;
      }
      for (int form = 0; form < 2; form++) {
        char bytes[8];
        utf8_encode(forms[form], bytes);
        r->first[(unsigned char)bytes[0]] = true;
      }
      return true;
    }
    case OP_SET:
      for (uint32_t c = 0; c < 128; c++)
        if (in_set(&r->sets[i->x], c, r->fold))
          r->first[c] = true;
      for (int byte = 128; byte < 256; byte++)
        r->first[byte] = true;
      return true;
    case OP_ANY:
    case OP_BACKREF:
    case OP_MATCH:
      return false;
    case OP_REPEAT:
      if (!find_first(r, pc + 1, seen, depth + 1))
        return false;
      if (i->x)
        return true;
      pc++;
      break;
    case OP_SPLIT:
      if (depth > 50 || !find_first(r, pc + i->x, seen, depth + 1))
        return false;
      pc += i->y - 1;
      break;
    case OP_JUMP:
      pc += i->x - 1;
      break;
    default:
      break;
    }
  }
}

static void regexp_free(Regexp *r) {
  if (!r)
    return;
  for (int i = 0; i < r->set_count; i++)
    free(r->sets[i].ranges);
  free(r->sets);
  free(r->code);
  free(r->pattern);
  free(r);
}

static Regexp *compile(const char *pattern, size_t length, bool fold,
                       bool literal, const char **error) {
  Regexp *r = calloc(1, sizeof(*r));
  Compiler c = {.regexp = r, .at = pattern, .end = pattern + length,
                .next_group = 1};
  *r = (Regexp){.pattern = malloc(length + 1), .pattern_length = length,
                .syntax_version = syntax_version,
                .fold = fold, .literal = literal};
  memcpy(r->pattern, pattern, length);
  r->pattern[length] = '\0';
  c.at = r->pattern;
  c.end = c.at + length;
  if (literal)
    while (c.at < c.end)
      emit(&c, OP_CHAR, (int)next_character(&c), 0);
  else {
    compile_alternatives(&c);
    if (!c.error && c.at < c.end)
      c.error = "Unmatched ) or \\)";
  }
  emit(&c, OP_MATCH, 0, 0);
  if (c.error) {
    *error = c.error;
    regexp_free(r);
    return NULL;
  }
  r->slot_count = (r->groups + 1) * 2 + c.loops;
  for (int i = 0; i < r->size; i++) {
    Instruction *at = &r->code[i];
    if ((at->op == OP_SAVE || at->op == OP_ADVANCED) && at->x < 0)
      at->x = (r->groups + 1) * 2 - 1 - at->x;
    if (at->op == OP_CHAR && fold)
      at->x = (int)fold_character((uint32_t)at->x);
  }
  bool *seen = calloc((size_t)r->size, sizeof(*seen));
  r->first_known = find_first(r, 0, seen, 0);
  free(seen);
  int count = 0;
  for (int byte = 0; byte < 256; byte++)
    if (r->first[byte]) {
      r->only_first = byte;
      count++;
    }
  if (count != 1)
    r->only_first = -1;
  return r;
}

static bool is_compiled(const Regexp *r, const char *pattern, size_t length,
                        bool fold, bool literal) {
  return r->pattern_length == length && r->fold == fold &&
         r->literal == literal &&
         (!r->syntactic || r->syntax_version == syntax_version) &&
         memcmp(r->pattern, pattern, length) == 0;
}

const Regexp *regexp_compile(const char *pattern, size_t length, bool fold,
                             bool literal, const char **error) {
  enum { KEPT = 24 };
  static Regexp *kept[KEPT];
  int at = 0;
  while (at < KEPT - 1 && kept[at] &&
         !is_compiled(kept[at], pattern, length, fold, literal))
    at++;
  Regexp *found = kept[at];
  if (!found || !is_compiled(found, pattern, length, fold, literal)) {
    Regexp *made = compile(pattern, length, fold, literal, error);
    if (!made)
      return NULL;
    regexp_free(found);
    found = made;
  }
  memmove(kept + 1, kept, (size_t)at * sizeof(*kept));
  return kept[0] = found;
}

/// Matching

/* What to do when the current way fails.  With PC >= 0, go on there at byte
 * AT, and if LEAST < AT later also at each earlier character down to it.
 * Otherwise put AT back into slot LEAST. */
typedef struct {
  int pc;
  size_t at, least;
} Choice;

static Choice *choices;
static size_t choice_capacity;

static bool push_choice(size_t *count, int pc, size_t at, size_t least) {
  if (*count == choice_capacity) {
    if (choice_capacity >= 1 << 21)
      return false;
    choice_capacity = choice_capacity ? choice_capacity * 2 : 256;
    choices = realloc(choices, choice_capacity * sizeof(*choices));
  }
  choices[(*count)++] = (Choice){pc, at, least};
  return true;
}

static uint32_t character_at(const RegexpText *text, size_t at,
                             size_t *width) {
  unsigned char byte = (unsigned char)text->text[at];
  if (byte < 128) {
    *width = 1;
    return byte;
  }
  uint32_t c = utf8_decode(text->text + at, text->length - at, width);
  if (!*width)
    *width = 1;
  return c;
}

static size_t previous_character(const char *text, size_t at) {
  do
    at--;
  while (at > 0 && ((unsigned char)text[at] & 0xC0) == 0x80);
  return at;
}

/* The width of the character at AT if it is what I matches, or 0. */
static size_t match_one(const Regexp *r, const Instruction *i,
                        const RegexpText *text, size_t at, size_t stop) {
  if (at >= stop)
    return 0;
  size_t width;
  uint32_t c = character_at(text, at, &width);
  bool matches = i->op == OP_CHAR
                     ? (r->fold ? fold_character(c) : c) == (uint32_t)i->x
                 : i->op == OP_ANY ? c != '\n'
                                   : in_set(&r->sets[i->x], c, r->fold);
  return matches && at + width <= stop ? width : 0;
}

static bool beside(const RegexpText *text, size_t at, bool before,
                   bool (*is)(uint32_t)) {
  size_t width;
  if (before)
    return at > 0 &&
           is(character_at(text, previous_character(text->text, at), &width));
  return at < text->length && is(character_at(text, at, &width));
}

static bool holds(Op op, const RegexpText *text, size_t at) {
  bool before = false, after = false;
  if (op >= OP_WORD_BOUNDARY) {
    bool (*is)(uint32_t) =
        op >= OP_SYMBOL_START ? symbol_character : isWordChar;
    before = beside(text, at, true, is);
    after = beside(text, at, false, is);
  }
  switch (op) {
  case OP_LINE_START:
    return at == 0 || text->text[at - 1] == '\n';
  case OP_LINE_END:
    return at == text->length || text->text[at] == '\n';
  case OP_TEXT_START:
    return at == 0;
  case OP_TEXT_END:
    return at == text->length;
  case OP_POINT:
    return at == text->point;
  case OP_WORD_BOUNDARY:
    return before != after || at == 0 || at == text->length;
  case OP_NOT_WORD_BOUNDARY:
    return before == after && at != 0 && at != text->length;
  case OP_WORD_START:
  case OP_SYMBOL_START:
    return !before && after;
  default:
    return before && !after;
  }
}

static size_t match_again(const Regexp *r, const RegexpText *text,
                          size_t start, size_t end, size_t at, size_t stop) {
  size_t length = end - start;
  if (!r->fold)
    return length <= stop - at &&
                   memcmp(text->text + start, text->text + at, length) == 0
               ? at + length
               : REGEXP_UNSET;
  while (start < end) {
    size_t one, other;
    if (at >= stop || fold_character(character_at(text, start, &one)) !=
                          fold_character(character_at(text, at, &other)))
      return REGEXP_UNSET;
    start += one;
    at += other;
  }
  return at;
}

static RegexpResult run(const Regexp *r, const RegexpText *text, size_t at,
                        size_t stop, size_t *slots) {
  size_t count = 0;
  int pc = 0;
  for (int i = 0; i < r->slot_count; i++)
    slots[i] = REGEXP_UNSET;
  slots[0] = at;
  for (;;) {
    const Instruction *i = &r->code[pc];
    bool failed = false;
    switch (i->op) {
    case OP_MATCH:
      slots[1] = at;
      return REGEXP_FOUND;
    case OP_CHAR:
    case OP_ANY:
    case OP_SET: {
      size_t width = match_one(r, i, text, at, stop);
      failed = !width;
      at += width;
      pc++;
      break;
    }
    case OP_REPEAT: {
      size_t width, times = 0, least = at;
      while ((width = match_one(r, i + 1, text, at, stop))) {
        at += width;
        if (++times == (size_t)i->x)
          least = at;
      }
      failed = times < (size_t)i->x;
      pc += 2;
      if (!failed && at > least &&
          !push_choice(&count, pc, previous_character(text->text, at), least))
        return REGEXP_TOO_COMPLEX;
      break;
    }
    case OP_SPLIT:
      if (!push_choice(&count, pc + i->y, at, at))
        return REGEXP_TOO_COMPLEX;
      pc += i->x;
      break;
    case OP_JUMP:
      pc += i->x;
      break;
    case OP_SAVE:
      if (!push_choice(&count, -1, slots[i->x], (size_t)i->x))
        return REGEXP_TOO_COMPLEX;
      slots[i->x] = at;
      pc++;
      break;
    case OP_ADVANCED:
      pc += slots[i->x] == at ? 2 : 1;
      break;
    case OP_BACKREF: {
      size_t start = slots[i->x * 2], end = slots[i->x * 2 + 1];
      size_t next = start == REGEXP_UNSET || end == REGEXP_UNSET
                        ? REGEXP_UNSET
                        : match_again(r, text, start, end, at, stop);
      failed = next == REGEXP_UNSET;
      if (!failed)
        at = next;
      pc++;
      break;
    }
    default:
      failed = !holds(i->op, text, at);
      pc++;
    }
    while (failed) {
      if (!count)
        return REGEXP_FAIL;
      Choice *choice = &choices[count - 1];
      if (choice->pc < 0) {
        slots[choice->least] = choice->at;
        count--;
        continue;
      }
      pc = choice->pc;
      at = choice->at;
      if (at > choice->least)
        choice->at = previous_character(text->text, at);
      else
        count--;
      failed = false;
    }
  }
}

RegexpResult regexp_match(const Regexp *r, const RegexpText *text, size_t at,
                          size_t stop, RegexpMatch *match) {
  size_t some[REGEXP_GROUPS * 2 + 32];
  size_t *slots = r->slot_count <= (int)(sizeof(some) / sizeof(*some))
                      ? some
                      : malloc((size_t)r->slot_count * sizeof(*slots));
  RegexpResult result = run(r, text, at, stop, slots);
  if (result == REGEXP_FOUND) {
    match->count = r->groups + 1;
    for (int i = 0; i < match->count; i++) {
      bool set = slots[i * 2] != REGEXP_UNSET && slots[i * 2 + 1] != REGEXP_UNSET;
      match->start[i] = set ? slots[i * 2] : REGEXP_UNSET;
      match->end[i] = set ? slots[i * 2 + 1] : REGEXP_UNSET;
    }
  }
  if (slots != some)
    free(slots);
  return result;
}

RegexpResult regexp_search(const Regexp *r, const RegexpText *text,
                           size_t from, size_t stop, bool backward,
                           RegexpMatch *match) {
  const char *bytes = text->text;
  if (backward) {
    for (size_t at = from;; at = previous_character(bytes, at)) {
      if (!r->first_known ||
          (at < text->length && r->first[(unsigned char)bytes[at]])) {
        RegexpResult result = regexp_match(r, text, at, from, match);
        if (result != REGEXP_FAIL)
          return result;
      }
      if (at <= stop)
        return REGEXP_FAIL;
    }
  }
  for (size_t at = from; at <= stop;) {
    if (r->first_known) {
      if (r->only_first >= 0) {
        const char *next = memchr(bytes + at, r->only_first, stop - at);
        if (!next)
          return REGEXP_FAIL;
        at = (size_t)(next - bytes);
      } else
        while (at < stop && !r->first[(unsigned char)bytes[at]])
          at++;
      if (at >= stop)
        return REGEXP_FAIL;
    }
    RegexpResult result = regexp_match(r, text, at, stop, match);
    if (result != REGEXP_FAIL)
      return result;
    if (at >= stop)
      break;
    do
      at++;
    while (at < stop && ((unsigned char)bytes[at] & 0xC0) == 0x80);
  }
  return REGEXP_FAIL;
}
