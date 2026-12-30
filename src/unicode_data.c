/* What Unicode says of characters: etc/UnicodeData.txt, read when needed.
 *
 * (get-char-code-property CHARACTER PROPERTY)
 * (unicode--put-names TABLE)
 *   Put the names of characters into the hash table TABLE, with their codes,
 *   as `ucs-names' of Emacs has them. */
#include "lisp_internal.h"
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

/* Lines "CODE;NAME;CATEGORY;..." in the order of the codes. */
static const char *data;
static size_t data_length;

static bool have_data(void) {
  static bool tried;
  if (tried)
    return data;
  tried = true;
  char *path = project_source_path("./etc/UnicodeData.txt");
  int file = path ? open(path, O_RDONLY | O_CLOEXEC) : -1;
  free(path);
  struct stat status;
  if (file < 0)
    return false;
  if (fstat(file, &status) == 0 && status.st_size > 0) {
    void *map =
        mmap(NULL, (size_t)status.st_size, PROT_READ, MAP_PRIVATE, file, 0);
    if (map != MAP_FAILED) {
      data = map;
      data_length = (size_t)status.st_size;
    }
  }
  close(file);
  return data;
}

enum {
  CODE, NAME, CATEGORY, COMBINING, BIDI, DECOMPOSITION, DECIMAL, DIGIT, NUMERIC,
  MIRRORED, OLD_NAME, COMMENT, UPPER, LOWER, TITLE, FIELDS
};

typedef struct {
  const char *start[FIELDS];
  size_t length[FIELDS];
  uint32_t code;
} Entry;

/* Read the line at AT; the place of the next one. */
static size_t read_entry(size_t at, Entry *entry) {
  const char *end = memchr(data + at, '\n', data_length - at);
  size_t stop = end ? (size_t)(end - data) : data_length;
  size_t next = stop + 1;
  for (int i = 0; i < FIELDS; i++) {
    const char *semicolon = memchr(data + at, ';', stop - at);
    size_t field = semicolon ? (size_t)(semicolon - data) : stop;
    entry->start[i] = data + at;
    entry->length[i] = field - at;
    at = field < stop ? field + 1 : stop;
  }
  entry->code = (uint32_t)strtoul(entry->start[CODE], NULL, 16);
  return next < data_length ? next : data_length;
}

static bool field_ends(const Entry *entry, int field, const char *text) {
  size_t length = strlen(text);
  return entry->length[field] >= length &&
         memcmp(entry->start[field] + entry->length[field] - length, text,
                length) == 0;
}

/* The entry for CODE, or the first one of the range it is in. */
static bool find_entry(uint32_t code, Entry *entry) {
  size_t low = 0, high = data_length;
  while (low < high) { // The last line that isn't after CODE starts in here
    size_t middle = low + (high - low) / 2, line = middle;
    while (line > low && data[line - 1] != '\n')
      line--;
    size_t next = read_entry(line, entry);
    if (entry->code == code)
      return true;
    if (entry->code > code) {
      high = line;
    } else {
      if (field_ends(entry, NAME, ", First>")) {
        Entry last;
        read_entry(next, &last);
        if (code <= last.code)
          return true;
      }
      low = next;
    }
  }
  return false;
}

/// Names

static Lisp hangul_name(uint32_t code) {
  static const char *const lead[] = {"G", "GG", "N", "D", "DD", "R", "M",
                                     "B", "BB", "S", "SS", "", "J", "JJ",
                                     "C", "K", "T", "P", "H"};
  static const char *const vowel[] = {"A", "AE", "YA", "YAE", "EO", "E", "YEO",
                                      "YE", "O", "WA", "WAE", "OE", "YO", "U",
                                      "WEO", "WE", "WI", "YU", "EU", "YI", "I"};
  static const char *const tail[] = {"", "G", "GG", "GS", "N", "NJ", "NH", "D",
                                     "L", "LG", "LM", "LB", "LS", "LT", "LP",
                                     "LH", "M", "B", "BS", "S", "SS", "NG", "J",
                                     "C", "K", "T", "P", "H"};
  char name[48];
  code -= 0xAC00;
  snprintf(name, sizeof(name), "HANGUL SYLLABLE %s%s%s", lead[code / 588],
           vowel[code % 588 / 28], tail[code % 28]);
  return lisp_string(name);
}

static Lisp text_of(const Entry *entry, int field) {
  if (!entry->length[field])
    return lisp_own(LISP_NIL);
  char *text = strndup(entry->start[field], entry->length[field]);
  Lisp result = lisp_string(text);
  free(text);
  return result;
}

static Lisp name_of(const Entry *entry, uint32_t code) {
  if (entry->length[NAME] && *entry->start[NAME] != '<')
    return text_of(entry, NAME);
  char name[48];
  if (strncmp(entry->start[NAME], "<Hangul", 7) == 0)
    return hangul_name(code);
  if (strncmp(entry->start[NAME], "<CJK", 4) == 0)
    snprintf(name, sizeof(name), "CJK UNIFIED IDEOGRAPH-%04X", code);
  else if (strncmp(entry->start[NAME], "<Tangut", 7) == 0)
    snprintf(name, sizeof(name), "TANGUT IDEOGRAPH-%04X", code);
  else
    return lisp_own(LISP_NIL);
  return lisp_string(name);
}

/* Ideographs and their like aren't in the table, as in Emacs. */
static bool ideograph(uint32_t code) {
  return (code >= 0xF900 && code < 0xFB00) ||
         (code >= 0x17000 && code < 0x1AFF0) ||
         (code >= 0x20000 && code < 0xE0000);
}

static void put_name(Lisp table, const char *start, size_t length,
                     uint32_t code, bool keep) {
  char *text = strndup(start, length);
  Lisp arguments[] = {lisp_string(text), lisp_int(code), table, LISP_NIL};
  free(text);
  if (keep) { // Not if another character has it now
    Lisp rest[] = {arguments[0], table};
    Lisp known = lisp_call_named("gethash", 2, rest);
    keep = !lisp_nil_p(known);
    lisp_drop(&known);
  }
  if (!keep) {
    Lisp done = lisp_call_named("puthash", 3, arguments);
    lisp_drop(&done);
  }
  lisp_drop(&arguments[0]);
  lisp_drop(&arguments[1]);
}

static Lisp put_names(Lisp table) {
  Entry entry;
  for (int old = 0; old < 2; old++)
    for (size_t at = 0; have_data() && at < data_length;) {
      at = read_entry(at, &entry);
      const char *name = entry.start[NAME];
      size_t length = entry.length[NAME];
      if (old) {
        if (entry.length[OLD_NAME])
          put_name(table, entry.start[OLD_NAME], entry.length[OLD_NAME],
                   entry.code, true);
        continue;
      }
      if (!length || *name == '<' || ideograph(entry.code))
        continue;
      put_name(table, name, length, entry.code, false);
      /* Unicode has it "lamda"; people don't. */
      const char *lamda = memmem(name, length, "LAMDA", 5);
      if (lamda && !entry.length[OLD_NAME]) {
        char *text = NULL;
        int before = (int)(lamda - name);
        int size = asprintf(&text, "%.*sLAMBDA%.*s", before, name,
                            (int)length - before - 5, lamda + 5);
        if (size > 0)
          put_name(table, text, (size_t)size, entry.code, false);
        free(text);
      }
    }
  for (uint32_t code = 0xAC00; code <= 0xD7A3; code++) {
    Lisp name = hangul_name(code);
    put_name(table, lisp_c_string(name), lisp_string_length(name), code, false);
    lisp_drop(&name);
  }
  return lisp_own(table);
}

/// Properties

static Lisp symbol_of(const Entry *entry, int field) {
  if (!entry->length[field])
    return lisp_own(LISP_NIL);
  char *text = strndup(entry->start[field], entry->length[field]);
  Lisp result = lisp_symbol(text);
  free(text);
  return result;
}

static Lisp character_of(const Entry *entry, int field) {
  return entry->length[field]
             ? lisp_int((int64_t)strtoul(entry->start[field], NULL, 16))
             : lisp_own(LISP_NIL);
}

static Lisp number_of(const Entry *entry, int field) {
  if (!entry->length[field])
    return lisp_own(LISP_NIL);
  char *end = NULL;
  long value = strtol(entry->start[field], &end, 10);
  if (*end == '/')
    return lisp_from_double((double)value / strtod(end + 1, NULL));
  return lisp_int(value);
}

/* (<TAG> CODE...), or the character alone if it stands for no other. */
static Lisp decomposition_of(const Entry *entry, uint32_t code) {
  Lisp parts[24];
  size_t count = 0;
  const char *at = entry->start[DECOMPOSITION],
             *end = at + entry->length[DECOMPOSITION];
  while (at < end && count < 24) {
    const char *stop = memchr(at, ' ', (size_t)(end - at));
    stop = stop ? stop : end;
    if (*at == '<') {
      char *tag = strndup(at + 1, (size_t)(stop - at) - 2);
      parts[count++] = lisp_symbol(tag);
      free(tag);
    } else {
      parts[count++] = lisp_int((int64_t)strtoul(at, NULL, 16));
    }
    at = stop + 1;
  }
  if (!count)
    parts[count++] = lisp_int(code);
  Lisp list = lisp_own(LISP_NIL);
  while (count) {
    Lisp longer = lisp_cons(parts[--count], list);
    lisp_drop(&parts[count]);
    lisp_drop(&list);
    list = longer;
  }
  return list;
}

static Lisp property_of(Lisp character, Lisp property) {
  if (!lisp_is_int(character))
    lisp_wrong_type_arg("get-char-code-property", 1, character);
  if (!lisp_is_symbol(property))
    lisp_wrong_type_arg("get-char-code-property", 2, property);
  int64_t code = lisp_c_int(character);
  const char *name = lisp_symbol_name(property);
  Entry entry;
  bool found = code >= 0 && code <= 0x10FFFF && have_data() &&
               find_entry((uint32_t)code, &entry);
  if (strcmp(name, "general-category") == 0)
    return found ? symbol_of(&entry, CATEGORY) : lisp_symbol("Cn");
  if (!found)
    return lisp_own(LISP_NIL);
  if (strcmp(name, "name") == 0)
    return name_of(&entry, (uint32_t)code);
  if (strcmp(name, "old-name") == 0)
    return text_of(&entry, OLD_NAME);
  if (strcmp(name, "canonical-combining-class") == 0)
    return number_of(&entry, COMBINING);
  if (strcmp(name, "bidi-class") == 0)
    return symbol_of(&entry, BIDI);
  if (strcmp(name, "decomposition") == 0)
    return decomposition_of(&entry, (uint32_t)code);
  if (strcmp(name, "decimal-digit-value") == 0)
    return number_of(&entry, DECIMAL);
  if (strcmp(name, "digit-value") == 0)
    return number_of(&entry, DIGIT);
  if (strcmp(name, "numeric-value") == 0)
    return number_of(&entry, NUMERIC);
  if (strcmp(name, "mirrored") == 0)
    return symbol_of(&entry, MIRRORED);
  if (strcmp(name, "uppercase") == 0)
    return character_of(&entry, UPPER);
  if (strcmp(name, "lowercase") == 0)
    return character_of(&entry, LOWER);
  if (strcmp(name, "titlecase") == 0)
    return character_of(&entry, TITLE);
  return lisp_own(LISP_NIL);
}

void init_unicode_data(void) {
  lisp_c_define_gsubr("get-char-code-property", 2, 0, 0, property_of);
  lisp_c_define_gsubr("unicode--put-names", 1, 0, 0, put_names);
}
