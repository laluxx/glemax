/* source_index.c --- find definitions and references in the sources
 *
 * A C function is known to Lisp by a string in a registration:
 *
 *     lisp_c_define_gsubr("goto-char", 1, 0, 0, lisp_goto_char);
 *     {"mapcar", 2, 0, 0, mapcar},
 *     DEFINE_SEARCH(search_forward, "search-forward", false, true)
 *
 * What is wanted is the function that the registration names.
 *
 * Text that is only in a buffer counts as well: that of a buffer without a
 * file, which goes by its name, and a file as it is being edited. */

#define _GNU_SOURCE
#include "source_index.h"
#include "buffer.h"
#include "lisp.h"
#include <ctype.h>
#include <dirent.h>
#include <fcntl.h>
#include <limits.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

typedef enum { KIND_FUNCTION, KIND_VARIABLE, KIND_FACE } Kind;

typedef struct {
  char *path;
  const char *text, *end;
  bool c;
  bool monad; /* May have definitions of Monad, which are not in parentheses */
  bool copy;  /* The text is allocated, not mapped */
} File;

typedef struct {
  File *files;
  size_t count, capacity;
  bool core; /* The library of Monad is among them */
} Files;

/// Files

static bool has_suffix(const char *name, const char *suffix) {
  size_t length = strlen(name), wanted = strlen(suffix);
  return length > wanted && strcmp(name + length - wanted, suffix) == 0;
}

static File *new_file(Files *files) {
  if (files->count == files->capacity) {
    size_t capacity = files->capacity ? files->capacity * 2 : 256;
    File *grown = realloc(files->files, capacity * sizeof(*grown));
    if (!grown)
      return NULL;
    files->files = grown;
    files->capacity = capacity;
  }
  return &files->files[files->count++];
}

static bool is_source(const char *path) {
  return has_suffix(path, ".c") || has_suffix(path, ".mon") ||
         has_suffix(path, ".el");
}

static void add_buffer(Files *files, Buffer *buffer, const char *path) {
  size_t length = 0;
  char *text = rope_to_string(buffer->rope, &length);
  File *file = text ? new_file(files) : NULL;
  if (!file) {
    free(text);
    return;
  }
  *file = (File){.path = strdup(path),
                 .text = text,
                 .end = text + length,
                 .c = has_suffix(path, ".c"),
                 .monad = !has_suffix(path, ".el"),
                 .copy = true};
}

/* The buffer where the text of PATH is newer than in the file, or NULL. */
static Buffer *edited_buffer(const char *path) {
  Buffer *buffer = all_buffers;
  if (buffer)
    do {
      if (buffer->modified && buffer->filename &&
          strcmp(buffer->filename, path) == 0)
        return buffer;
      buffer = buffer->next;
    } while (buffer && buffer != all_buffers);
  return NULL;
}

static void add_file(Files *files, const char *path) {
  if (!is_source(path))
    return;
  for (size_t i = 0; i < files->count; i++)
    if (strcmp(files->files[i].path, path) == 0)
      return;
  Buffer *edited = edited_buffer(path);
  if (edited) {
    add_buffer(files, edited, path);
    return;
  }
  int descriptor = open(path, O_RDONLY | O_CLOEXEC);
  if (descriptor < 0)
    return;
  struct stat status;
  void *text = MAP_FAILED;
  if (fstat(descriptor, &status) == 0 && S_ISREG(status.st_mode) &&
      status.st_size > 0)
    text = mmap(NULL, (size_t)status.st_size, PROT_READ, MAP_PRIVATE,
                descriptor, 0);
  close(descriptor);
  if (text == MAP_FAILED)
    return;
  File *file = new_file(files);
  if (!file) {
    munmap(text, (size_t)status.st_size);
    return;
  }
  *file = (File){.path = strdup(path),
                 .text = text,
                 .end = (const char *)text + status.st_size,
                 .c = has_suffix(path, ".c"),
                 .monad = has_suffix(path, ".mon")};
}

/* Does BUFFER hold code of Lisp or Monad? */
static bool holds_code(Buffer *buffer) {
  static Lisp name;
  Lisp mode = buffer_local_value(lisp_cached_symbol(&name, "major-mode"),
                                 buffer);
  const char *text = lisp_is_symbol(mode) ? lisp_symbol_name(mode) : "";
  static const char *const modes[] = {"scratch-mode", "monad-mode",
                                      "lisp-interaction-mode",
                                      "emacs-lisp-mode", "scheme-mode"};
  bool code = false;
  for (size_t i = 0; i < sizeof(modes) / sizeof(*modes); i++)
    code |= strcmp(text, modes[i]) == 0;
  lisp_drop(&mode);
  return code;
}

/* What was typed, and may be saved nowhere */
static void add_buffers(Files *files) {
  Buffer *buffer = all_buffers;
  if (buffer)
    do {
      if (holds_code(buffer)) {
        if (buffer->filename)
          add_file(files, buffer->filename);
        else if (buffer->name && buffer->name[0] != ' ')
          add_buffer(files, buffer, buffer->name);
      }
      buffer = buffer->next;
    } while (buffer && buffer != all_buffers);
}

static int visible(const struct dirent *entry) {
  return entry->d_name[0] != '.';
}

static void add_directory(Files *files, const char *directory) {
  struct dirent **entries;
  int count = scandir(directory, &entries, visible, alphasort);
  for (int i = 0; i < count; i++) {
    char path[PATH_MAX];
    if (snprintf(path, sizeof(path), "%s/%s", directory, entries[i]->d_name) <
        (int)sizeof(path))
      add_file(files, path);
    free(entries[i]);
  }
  if (count >= 0)
    free(entries);
}

/* The directory with the sources of this program: what the environment says,
 * that of the program, or the current one. */
static const char *root_directory(void) {
  static char root[PATH_MAX];
  if (*root)
    return root;
  const char *given = getenv("GLEMAX_PROJECT_ROOT");
  if (given && realpath(given, root))
    return root;
  ssize_t length = readlink("/proc/self/exe", root, sizeof(root) - 1);
  if (length > 0) {
    root[length] = '\0';
    char *slash = strrchr(root, '/');
    char probe[PATH_MAX + 16];
    if (slash)
      *slash = '\0';
    snprintf(probe, sizeof(probe), "%s/src/lisp.c", root);
    if (access(probe, R_OK) == 0)
      return root;
  }
  if (!realpath(".", root))
    strcpy(root, ".");
  return root;
}

/* DIRECTORY and what is below, but not the parts that only test it */
static void add_tree(Files *files, const char *directory) {
  static const char *const skipped[] = {"Compiler", "bootstrap", "docs",
                                        "prelude",  "proofs",    "releases",
                                        "tests",    "Test",      "tools"};
  add_directory(files, directory);
  struct dirent **entries;
  int count = scandir(directory, &entries, visible, alphasort);
  for (int i = 0; i < count; i++) {
    char path[PATH_MAX];
    bool skip = entries[i]->d_type != DT_DIR;
    for (size_t k = 0; k < sizeof(skipped) / sizeof(*skipped); k++)
      skip |= strcmp(entries[i]->d_name, skipped[k]) == 0;
    if (!skip && snprintf(path, sizeof(path), "%s/%s", directory,
                          entries[i]->d_name) < (int)sizeof(path))
      add_tree(files, path);
    free(entries[i]);
  }
  if (count >= 0)
    free(entries);
}

/* The library of Monad, and the compiler that has its primitives */
static void open_core(Files *files) {
  if (files->core)
    return;
  files->core = true;
  const char *core = getenv("MONAD_CORE");
  char path[PATH_MAX], name[PATH_MAX + 32];
  if (!core || !realpath(core, path))
    return;
  static const char *const parts[] = {"/prelude", "", "/Compiler"};
  for (size_t i = 0; i < sizeof(parts) / sizeof(*parts); i++) {
    snprintf(name, sizeof(name), "%s%s", path, parts[i]);
    add_tree(files, name);
  }
  snprintf(name, sizeof(name), "%s/../src/runtime.c", path);
  char *real = realpath(name, NULL);
  if (real)
    add_file(files, real);
  free(real);
  snprintf(name, sizeof(name), "%s/../src/codegen.c", path);
  real = realpath(name, NULL);
  if (real)
    add_file(files, real);
  free(real);
}

static void open_files(Files *files, Lisp directories) {
  static const char *const own[] = {"lisp", "lisp/progmodes", "src"};
  char path[PATH_MAX + 32];
  add_buffers(files);
  for (size_t i = 0; i < sizeof(own) / sizeof(*own); i++) {
    snprintf(path, sizeof(path), "%s/%s", root_directory(), own[i]);
    add_directory(files, path);
  }
  snprintf(path, sizeof(path), "%s/init.mon", root_directory());
  add_file(files, path);
  for (; lisp_is_cons(directories);
       directories = lisp_cdr_borrowed(directories)) {
    Lisp name = lisp_car_borrowed(directories);
    char *real = lisp_is_string(name) ? realpath(lisp_c_string(name), NULL)
                                      : NULL;
    struct stat status;
    if (real && stat(real, &status) == 0) {
      if (S_ISDIR(status.st_mode))
        add_directory(files, real);
      else
        add_file(files, real);
    }
    free(real);
  }
}

static void close_files(Files *files) {
  for (size_t i = 0; i < files->count; i++) {
    File *file = &files->files[i];
    if (file->copy)
      free((void *)file->text);
    else
      munmap((void *)file->text, (size_t)(file->end - file->text));
    free(file->path);
  }
  free(files->files);
}

/// Text

static size_t characters(const char *from, const char *to) {
  size_t count = 0;
  for (; from < to; from++)
    count += ((unsigned char)*from & 0xC0) != 0x80;
  return count;
}

static const char *line_start(const File *file, const char *at) {
  while (at > file->text && at[-1] != '\n')
    at--;
  return at;
}

static const char *line_end(const File *file, const char *at) {
  const char *end = memchr(at, '\n', (size_t)(file->end - at));
  return end ? end : file->end;
}

static bool name_char(char c, bool in_c) {
  return isalnum((unsigned char)c) || c == '_' || (unsigned char)c >= 0x80 ||
         (!in_c && c && strchr("-+*/<>=!?:.%&$~^@{}|", c));
}

/* What follows the string, the comment or the character AT, or AT. */
static const char *skip_opaque(const File *file, const char *at) {
  const char *end = file->end;
  if (*at == '"' || (file->c && *at == '\'')) {
    char quote = *at;
    for (at++; at < end && *at != quote; at++)
      if (*at == '\\')
        at++;
    return at < end ? at + 1 : end;
  }
  if (file->c) {
    if (*at == '/' && at + 1 < end && at[1] == '/')
      return line_end(file, at);
    if (*at == '/' && at + 1 < end && at[1] == '*') {
      const char *close = memmem(at + 2, (size_t)(end - at - 2), "*/", 2);
      return close ? close + 2 : end;
    }
    return at;
  }
  if (*at == ';')
    return line_end(file, at);
  /* ?( and ?\( but not the end of a name, as in `null?' */
  if (*at == '?' && at + 1 < end &&
      (at == file->text || !name_char(at[-1], false))) {
    if (at[1] == '\\')
      return at + 3 < end ? at + 3 : end;
    if (!isspace((unsigned char)at[1]) &&
        (at + 2 >= end || !name_char(at[2], false)))
      return at + 2;
  }
  if (*at == '#' && at + 2 < end && at[1] == '\\')
    return at + 3;
  if (*at == '\\' && at + 1 < end)
    return at + 2;
  return at;
}

static bool opens(char c) { return c == '(' || c == '[' || c == '{'; }
static bool closes(char c) { return c == ')' || c == ']' || c == '}'; }

/* What follows the bracket that closes the one AT, or NULL. */
static const char *skip_group(const File *file, const char *at) {
  int depth = 0;
  while (at < file->end) {
    const char *after = skip_opaque(file, at);
    if (after > at) {
      at = after;
      continue;
    }
    if (opens(*at))
      depth++;
    else if (closes(*at) && --depth <= 0)
      return at + 1;
    at++;
  }
  return NULL;
}

static const char *skip_space(const File *file, const char *at) {
  while (at < file->end && isspace((unsigned char)*at))
    at++;
  return at;
}

static bool same(const char *start, const char *end, const char *name) {
  size_t length = strlen(name);
  return (size_t)(end - start) == length && memcmp(start, name, length) == 0;
}

static const char *name_end(const File *file, const char *at) {
  while (at < file->end && name_char(*at, file->c))
    at++;
  return at;
}

/// Definitions

typedef struct {
  const File *file;
  const char *start, *end;
  char name[128]; // Of the C function
  const char *comment; // Where the comment above starts, or NULL
} Definition;

/* The function NAME that FILE defines: a name on a line that starts one. */
static bool find_c_function(const File *file, const char *name,
                            Definition *definition) {
  size_t length = strlen(name);
  const char *at = file->text;
  while ((at = memmem(at, (size_t)(file->end - at), name, length))) {
    const char *found = at;
    at += length;
    if (at >= file->end || *at != '(' || found == file->text ||
        name_char(found[-1], true))
      continue;
    const char *start = line_start(file, found);
    if (!isalpha((unsigned char)*start) || start == found)
      continue;
    const char *after = skip_group(file, at);
    if (!after)
      continue;
    after = skip_space(file, after);
    if (after >= file->end || *after != '{')
      continue;
    const char *end = skip_group(file, after);
    *definition = (Definition){file, start, end ? end : file->end, "", NULL};
    snprintf(definition->name, sizeof(definition->name), "%s", name);
    return true;
  }
  return false;
}

static bool find_c_function_anywhere(const Files *files, const File *first,
                                     const char *name,
                                     Definition *definition) {
  if (find_c_function(first, name, definition))
    return true;
  for (size_t i = 0; i < files->count; i++)
    if (files->files[i].c && &files->files[i] != first &&
        find_c_function(&files->files[i], name, definition))
      return true;
  return false;
}

enum { MOST_NAMES = 16 };
typedef struct {
  char name[MOST_NAMES][128];
  int count;
} Names;

/* The names between AT and END that are not in strings or comments. */
static Names names_between(const File *file, const char *at,
                           const char *end) {
  Names names = {0};
  while (at < end) {
    const char *after = skip_opaque(file, at);
    if (after == at && !name_char(*at, true))
      after = at + 1;
    else if (after == at) {
      after = name_end(file, at);
      if (!isdigit((unsigned char)*at) && after - at < 128 &&
          names.count < MOST_NAMES)
        memcpy(names.name[names.count++], at, (size_t)(after - at));
    }
    at = after;
  }
  return names;
}

/* Of the names between AT and END, the last one that is a function, except
 * one that is only there to put things into Lisp's form. */
static bool find_named_function(const Files *files, const File *file,
                                const char *at, const char *end,
                                Definition *definition) {
  Names names = names_between(file, at, end);
  while (names.count-- > 0)
    if (strncmp(names.name[names.count], "lisp_from_", 10) != 0 &&
        find_c_function_anywhere(files, file, names.name[names.count],
                                 definition))
      return true;
  return false;
}

/* The same for a function that a macro makes out of another one:
 * DEFINE_COMMAND(lisp_name, function, 0) */
static bool find_made_function(const Files *files, const File *file,
                               const char *at, const char *end,
                               Definition *definition) {
  Names names = names_between(file, at, end);
  while (names.count-- > 0) {
    const char *name = names.name[names.count];
    size_t length = strlen(name);
    const char *made = file->text, *line = NULL, *after = NULL;
    while ((made = memmem(made, (size_t)(file->end - made), name, length))) {
      const char *open = made;
      made += length;
      while (open > file->text && isspace((unsigned char)open[-1]))
        open--;
      if (made >= file->end || *made != ',' || open == file->text ||
          open[-1] != '(')
        continue;
      line = line_start(file, open);
      after = skip_group(file, open - 1);
      if (isupper((unsigned char)*line))
        break;
    }
    if (!made)
      continue;
    if (!after)
      continue;
    if (!find_named_function(files, file, made, after,
                             definition))
      *definition = (Definition){file, line, after, "", NULL};
    return true;
  }
  return false;
}

/* The bracket that is still open AT. */
static const char *enclosing_bracket(const File *file, const char *at) {
  int depth = 0;
  const char *limit = at - file->text > 2000 ? at - 2000 : file->text;
  while (at-- > limit) {
    if (*at == '"') { // Go over the string
      while (at > limit && (at[-1] != '"' || (at - 1 > limit && at[-2] == '\\')))
        at--;
      at--;
      continue;
    }
    if (closes(*at))
      depth++;
    else if (opens(*at) && depth-- == 0)
      return at;
    else if (*at == ';' && depth == 0)
      return NULL;
  }
  return NULL;
}

static bool contains_word(const char *start, const char *end,
                          const char *word) {
  size_t length = strlen(word);
  for (; start + length <= end; start++)
    if (strncasecmp(start, word, length) == 0)
      return true;
  return false;
}

/* A comment right above a C function belongs to it. */
static const char *with_comment(const File *file, const char *start) {
  const char *at = start;
  while (at > file->text) {
    const char *line = line_start(file, at - 1);
    if (line + 1 < at && line[0] == '/' && line[1] == '/') {
      at = line;
      continue;
    }
    const char *end = at - 1;
    while (end > line && isspace((unsigned char)end[-1]))
      end--;
    if (at == start && end - line >= 2 && end[-1] == '/' && end[-2] == '*')
      for (const char *open = end - 2; open-- > file->text;)
        if (open[0] == '/' && open[1] == '*')
          return open == line_start(file, open) ? open : start;
    break;
  }
  return at;
}

/* Find what registers NAME.  2 for a function, 1 for only a registration. */
static int find_c_definition(const Files *files, const File *file,
                             const char *name, Kind kind,
                             Definition *definition) {
  char quoted[512];
  int length = snprintf(quoted, sizeof(quoted), "\"%s\"", name);
  if (length >= (int)sizeof(quoted))
    return 0;
  int best = 0;
  const char *at = file->text;
  while ((at = memmem(at, (size_t)(file->end - at), quoted, (size_t)length))) {
    const char *found = at;
    at += length;
    const char *open = enclosing_bracket(file, found);
    if (!open)
      continue;
    const char *head = open, *before = found;
    while (head > file->text && name_char(head[-1], true))
      head--;
    while (before > open + 1 && isspace((unsigned char)before[-1]))
      before--;
    if (*open == '(' && kind == KIND_VARIABLE &&
        contains_word(head, open, "symbol")) {
      /* set_default(lisp_symbol("tab-width"), ...) */
      open = enclosing_bracket(file, head);
      if (!open || *open != '(')
        continue;
      for (head = open; head > file->text && name_char(head[-1], true);)
        head--;
      if (!contains_word(head, open, "set_default") &&
          !contains_word(head, open, "define"))
        continue;
    } else if (*open == '(') {
      bool defines = contains_word(head, open, "define") ||
                     contains_word(head, open, "register");
      bool function = !same(head, open, "lisp_c_define") &&
                      !contains_word(head, open, "variable");
      if (!defines || function != (kind == KIND_FUNCTION))
        continue;
    } else if (*open != '{' || before != open + 1 || at >= file->end ||
               *at != ',') {
      continue;
    } else { // {"NAME", "OTHER"} only translates it
      const char *next = skip_space(file, at + 1);
      if (next >= file->end || *next == '"' ||
          (kind == KIND_FACE) != (strncmp(next, "FACE_", 5) == 0))
        continue;
    }
    const char *close = skip_group(file, open);
    if (!close)
      continue;
    Definition new;
    if (kind == KIND_FUNCTION &&
        find_named_function(files, file, open + 1, close, &new)) {
      *definition = new;
      return 2;
    }
    const char *start = line_start(file, head);
    if (*open == '(' && kind == KIND_FUNCTION && start == head) {
      *definition = (Definition){file, start, line_end(file, close), "", NULL};
      return 2;
    }
    if (kind == KIND_FUNCTION && *open == '(' &&
        find_made_function(files, file, open + 1, close, &new)) {
      *definition = new;
      return 2;
    }
    if (!best) {
      while (start < file->end && isspace((unsigned char)*start))
        start++;
      *definition = (Definition){file, start, line_end(file, close), "", NULL};
      best = 1;
    }
  }
  return best;
}

/* The function of Monad's runtime for NAME, which its compiler lists:
 *
 *     env_insert_builtin(ctx->env, "car", 1, 0, "Get first ...", NULL);
 */
static int find_builtin(const Files *files, const File *file, const char *name,
                        Definition *definition) {
  char quoted[256], c_name[256];
  int length = snprintf(quoted, sizeof(quoted), "\"%s\"", name);
  if (length >= (int)sizeof(quoted))
    return 0;
  const char *at = file->text, *line = NULL;
  while ((at = memmem(at, (size_t)(file->end - at), quoted, (size_t)length))) {
    line = skip_space(file, line_start(file, at));
    if (strncmp(line, "env_insert_builtin", 18) == 0)
      break;
    at += length;
  }
  if (!at)
    return 0;
  static const char *const prefixes[] = {"rt_list_", "rt_", "rt_value_",
                                         "__rt_"};
  for (size_t i = 0; i < sizeof(prefixes) / sizeof(*prefixes); i++) {
    snprintf(c_name, sizeof(c_name), "%s%s", prefixes[i], name);
    size_t used = strlen(c_name);
    if (used && c_name[used - 1] == '?')
      c_name[used - 1] = '\0';
    for (char *c = c_name; *c; c++)
      if (*c == '-')
        *c = '_';
    if (find_c_function_anywhere(files, file, c_name, definition))
      return 2;
  }
  *definition = (Definition){.file = file, .start = line,
                             .end = line_end(file, line)};
  return 1;
}

static bool declaring_word(const char *start, const char *end) {
  static const char *const words[] = {
      "define", "primitive", "method", "pattern", "opaque", "data",
      "type",   "record",    "class",  "layout",  "alias",  "infix"};
  for (size_t i = 0; i < sizeof(words) / sizeof(*words); i++)
    if (same(start, end, words[i]))
      return true;
  return false;
}

/* Is NAME among what the declaration FROM, a keyword of Monad and the names
 * after it, defines?
 *
 *     define intersections ⋂ :: Eq a => {{a}} -> Maybe {a}
 *     define [∅ :: {a}] empty-set
 *     data Maybe a */
static bool declares(const File *file, const char *from, const char *name) {
  const char *end = line_end(file, from), *at = from;
  bool first = true, found = false;
  while (at < end) {
    while (at < end && *at == ' ')
      at++;
    if (at >= end)
      break;
    if (opens(*at)) {
      const char *word = at + 1, *stop = name_end(file, word);
      return first && same(word, stop, name);
    }
    const char *stop = name_end(file, at);
    if (stop == at || same(at, stop, "::") || same(at, stop, ":"))
      return found && stop > at;
    if (same(at, stop, name)) {
      if (first)
        return true;
      found = true; /* If a type follows */
    }
    first = false;
    at = stop;
  }
  return false;
}

/* The declaration of NAME without parentheses, as in the library of Monad: 3,
 * or 2 for a constructor or a method that belongs to one, or 0. */
static int find_monad_definition(const File *file, const char *name,
                                 Definition *definition) {
  size_t length = strlen(name);
  const char *at = file->text, *best = NULL;
  int rank = 0;
  while (rank < 3 &&
         (at = memmem(at, (size_t)(file->end - at), name, length))) {
    const char *found = at;
    at += length;
    if (found == file->text || name_char(found[-1], false) ||
        (at < file->end && name_char(*at, false)))
      continue;
    const char *line = line_start(file, found), *stop = name_end(file, line);
    if (stop > line) {
      bool keyword = declaring_word(line, stop);
      const char *names = stop;
      if (keyword && same(line, stop, "class")) { /* class Eq a => Ord a */
        const char *arrow =
            memmem(line, (size_t)(line_end(file, line) - line), "=>", 2);
        names = arrow && arrow < found ? arrow + 2 : names;
      }
      if (keyword && declares(file, names, name)) {
        best = line;
        rank = 3;
        continue;
      }
    }
    /* | Just a, {LT EQ GT}, or an indented `name :: type' */
    const char *before = found;
    while (before > line && before[-1] == ' ')
      before--;
    const char *next = at;
    while (next < file->end && *next == ' ')
      next++;
    bool constructor = before > line && strchr("|={", before[-1]);
    bool method = before == line && found > line && file->end - next > 2 &&
                  next[0] == ':' && next[1] == ':';
    if (rank || (!constructor && !method))
      continue;
    const char *owner = line; /* The line that starts the declaration */
    while (owner > file->text && !name_char(*owner, false))
      owner = line_start(file, owner - 1);
    const char *owner_end = name_end(file, owner);
    if (constructor
            ? same(owner, owner_end, "data") || same(owner, owner_end, "type")
            : same(owner, owner_end, "class")) {
      best = owner;
      rank = 2;
    }
  }
  if (!best)
    return 0;
  /* It goes on until something else starts a line. */
  const char *end = line_end(file, best);
  for (const char *line = end; line < file->end;) {
    line++;
    if (line < file->end && *line != ' ' && *line != '\t' && *line != '\n')
      break;
    const char *stop = line_end(file, line);
    if (skip_space(file, line) < stop)
      end = stop;
    line = stop;
  }
  const char *comment = best;
  while (comment > file->text) { /* | What it does */
    const char *line = line_start(file, comment - 1);
    if (*line != '|')
      break;
    comment = line;
  }
  *definition = (Definition){
      .file = file, .start = best, .end = end,
      .comment = comment < best ? comment : NULL};
  return rank;
}

/* Does the word that starts a form define a KIND? */
static bool definer(const char *start, const char *end, Kind kind,
                    bool parenthesis) {
  static const char *const functions[] = {
      "defun", "defmacro", "defsubst", "cl-defun", "cl-defmacro", "defalias",
      "define-minor-mode", "define-derived-mode", "cl-defgeneric",
      "define-globalized-minor-mode", "define-inline", "cl-defsubst",
      "define-compilation-mode", "define-generic-mode", "define-syntax",
      "define-obsolete-function-alias"};
  static const char *const variables[] = {
      "defvar", "defcustom", "defconst", "defvar-local", "defvar-keymap",
      "define-minor-mode", "define-globalized-minor-mode", "defvaralias",
      "define-obsolete-variable-alias"};
  if (same(start, end, "define"))
    return kind == KIND_FUNCTION || (kind == KIND_VARIABLE && !parenthesis);
  if (parenthesis && !same(start, end, "define-syntax"))
    return false; // `(defalias (car X) ...)' does not define `car'
  if (kind == KIND_FACE)
    return same(start, end, "defface");
  const char *const *words = kind == KIND_FUNCTION ? functions : variables;
  size_t count = kind == KIND_FUNCTION
                     ? sizeof(functions) / sizeof(*functions)
                     : sizeof(variables) / sizeof(*variables);
  for (size_t i = 0; i < count; i++)
    if (same(start, end, words[i]))
      return true;
  return false;
}

/* The form that defines NAME: 3 if it starts a line, 2 if it is indented, 1 if
 * it is something else named so. */
static int find_lisp_definition(const File *file, const char *name, Kind kind,
                                Definition *definition) {
  size_t length = strlen(name);
  const char *at = file->text;
  int best = 0;
  while (best < 3 &&
         (at = memmem(at, (size_t)(file->end - at), name, length))) {
    const char *found = at;
    at += length;
    if (found == file->text || name_char(found[-1], false) ||
        (at < file->end && name_char(*at, false)))
      continue;
    const char *before = found;
    bool parenthesis = strchr("([", before[-1]) != NULL;
    if (parenthesis || before[-1] == '\'')
      before--;
    while (before > file->text && isspace((unsigned char)before[-1]))
      before--;
    const char *word = before;
    while (word > file->text && name_char(word[-1], false))
      word--;
    if (word == before || word == file->text || word[-1] != '(' ||
        !definer(word, before, kind, parenthesis))
      continue;
    const char *start = word - 1, *line = line_start(file, start);
    if (memchr(line, ';', (size_t)(start - line)))
      continue; // A comment
    int rank = line == start ? 3 : 2;
    /* A variable that holds a function counts less than `(define (NAME'. */
    if (kind == KIND_FUNCTION && !parenthesis && same(word, before, "define"))
      rank = 1;
    /* (defvar NAME) only declares it */
    const char *next = skip_space(file, at);
    if (kind == KIND_VARIABLE && next < file->end && *next == ')')
      continue;
    if (rank <= best)
      continue;
    const char *end = skip_group(file, start);
    *definition = (Definition){file, start, end ? end : line_end(file, start),
                               "", NULL};
    best = rank;
  }
  return best;
}

static Kind kind_argument(Lisp kind) {
  const char *name = lisp_is_symbol(kind) ? lisp_symbol_name(kind) : "function";
  return strcmp(name, "variable") == 0 ? KIND_VARIABLE
         : strcmp(name, "face") == 0   ? KIND_FACE
                                        : KIND_FUNCTION;
}

static Lisp list_of(Lisp *items, size_t count) {
  Lisp list = lisp_own(LISP_NIL);
  while (count-- > 0) {
    Lisp rest = list;
    list = lisp_cons(items[count], rest);
    lisp_drop(&rest);
    lisp_drop(&items[count]);
  }
  return list;
}

static const char *name_argument(const char *function, Lisp name) {
  if (lisp_is_symbol(name))
    return lisp_symbol_name(name);
  if (lisp_is_procedure(name)) { // What a function's name means in Monad
    static char copy[256];
    char *named = lisp_proc_name(name);
    snprintf(copy, sizeof(copy), "%s", named ? named : "");
    free(named);
    return copy;
  }
  if (!lisp_is_string(name))
    lisp_wrong_type_arg(function, 1, name);
  return lisp_c_string(name);
}

/* How well FILE defines NAME, in 0...6.  Lisp comes first: it may replace a
 * function of C. */
static int define_in(const Files *files, const File *file, const char *name,
                     Kind wanted, Definition *definition) {
  if (file->c) {
    static const int ranks[] = {0, 1, 5};
    return ranks[find_c_definition(files, file, name, wanted, definition)];
  }
  static const int ranks[] = {0, 2, 4, 6}, declared[] = {0, 0, 3, 6};
  int rank = ranks[find_lisp_definition(file, name, wanted, definition)];
  if (rank && wanted == KIND_VARIABLE && has_suffix(file->path, "/init.mon"))
    rank = 1; // That is where it is changed
  Definition other;
  if (file->monad && rank < 6 && wanted != KIND_FACE) {
    int more = declared[find_monad_definition(file, name, &other)];
    if (more > rank) {
      *definition = other;
      rank = more;
    }
  }
  return rank;
}

/* Find NAME in FILES, and then in the library of Monad, whose files are added
 * to them. */
static bool find_definition(Files *files, const char *name, Kind wanted,
                            Definition *found, bool *in_core) {
  int best = 0;
  Definition other;
  for (size_t i = 0; i < files->count && best < 6; i++) {
    int rank = define_in(files, &files->files[i], name, wanted, &other);
    if (rank > best) {
      best = rank;
      *found = other;
    }
  }
  *in_core = false;
  if (best || wanted == KIND_FACE)
    return best > 0;
  size_t own = files->count;
  open_core(files);
  for (size_t i = own; i < files->count && best < 6; i++) {
    const File *file = &files->files[i];
    int rank = file->c ? find_builtin(files, file, name, &other)
                       : define_in(files, file, name, wanted, &other);
    if (rank > best) {
      best = rank;
      *found = other;
    }
  }
  *in_core = best > 0;
  return best > 0;
}

/* (source-definition NAME KIND &optional DIRECTORIES)
 * The value is (FILE START END C-NAME CODE), or nil.  FILE is the name of a
 * buffer if there is no file.  START is before the comment above the
 * definition, and CODE where it starts itself. */
static Lisp source_definition(Lisp symbol, Lisp kind, Lisp directories) {
  const char *name = name_argument("source-definition", symbol);
  if (!*name)
    return lisp_own(LISP_NIL);
  Files files = {0};
  open_files(&files, directories);
  Definition found = {0};
  bool in_core;
  Lisp result = lisp_own(LISP_NIL);
  if (find_definition(&files, name, kind_argument(kind), &found, &in_core)) {
    const File *file = found.file;
    const char *start = found.comment ? found.comment
                        : file->c && *found.name
                            ? with_comment(file, found.start)
                            : found.start;
    Lisp items[] = {lisp_string(file->path),
                    lisp_from_size_t(characters(file->text, start)),
                    lisp_from_size_t(characters(file->text, found.end)),
                    *found.name ? lisp_string(found.name) : lisp_own(LISP_NIL),
                    lisp_from_size_t(characters(file->text, found.start))};
    result = list_of(items, 5);
  }
  close_files(&files);
  return result;
}

/// References

typedef struct {
  Lisp *items;
  size_t count, capacity;
} Items;

static void add_item(Items *items, Lisp item) {
  if (items->count == items->capacity) {
    items->capacity = items->capacity ? items->capacity * 2 : 16;
    items->items = realloc(items->items, items->capacity * sizeof(Lisp));
    if (!items->items)
      abort();
  }
  items->items[items->count++] = item;
}

/* The first two words of the form at START, such as "defun foo". */
static Lisp form_head(const File *file, const char *start) {
  const char *word = start + 1, *end = name_end(file, word);
  const char *name = skip_space(file, end);
  while (name < file->end && strchr("'([", *name))
    name++;
  const char *last = name_end(file, name);
  if (name < file->end && *name == '"') { // (keymap-global-set "C-x f" ...)
    last = skip_opaque(file, name);
    if (last - name > 40)
      last = name;
  }
  char head[256];
  snprintf(head, sizeof(head), "%.*s %.*s", (int)(end - word), word,
           (int)(last - name), name);
  return lisp_string(head);
}

/* (START COUNT HEAD FORM): where the first reference is, how many there are in
 * the form, what that is and where it starts. */
static Lisp reference(const File *file, const char *first, int count,
                      Lisp head, const char *form) {
  Lisp items[] = {lisp_from_size_t(characters(file->text, first)),
                  lisp_int(count), head,
                  lisp_from_size_t(characters(file->text, form))};
  return list_of(items, 4);
}

static void lisp_references(const File *file, const char *name,
                            Items *references) {
  size_t length = strlen(name);
  if (!memmem(file->text, (size_t)(file->end - file->text), name, length))
    return;
  const char *form = NULL, *first = NULL, *at = file->text;
  int depth = 0, count = 0;
  while (at < file->end) {
    const char *after = skip_opaque(file, at);
    if (after > at) {
      at = after;
    } else if (opens(*at) && *at != '{') {
      if (depth++ == 0) {
        /* Else it belongs to a declaration; see `monad_references' */
        bool own = !file->monad || at == file->text || at[-1] == '\n';
        form = own ? at : NULL;
        count = 0;
      }
      at++;
    } else if (closes(*at) && *at != '}') {
      if (depth > 0 && --depth == 0 && count)
        add_item(references, reference(file, first, count,
                                       form_head(file, form), form));
      at++;
    } else if (name_char(*at, false)) {
      after = name_end(file, at);
      if ((size_t)(after - at) == length && memcmp(at, name, length) == 0 &&
          form) {
        /* The name in its own definition is none. */
        const char *before = at;
        while (before > form && strchr("'([ \n\t", before[-1]))
          before--;
        const char *word = before;
        while (word > form && name_char(word[-1], false))
          word--;
        bool own = word == form + 1 && before - word >= 3 &&
                   memcmp(word, "def", 3) == 0;
        if (!own && count++ == 0)
          first = at;
      }
      at = after > at ? after : at + 1;
    } else {
      at++;
    }
  }
}

/* Those in declarations that are not in parentheses */
static void monad_references(const File *file, const char *name,
                             Items *references) {
  size_t length = strlen(name);
  const char *at = file->text, *form = NULL, *first = NULL;
  int count = 0;
  for (bool more = true; more;) {
    at = memmem(at, (size_t)(file->end - at), name, length);
    more = at != NULL;
    const char *start = NULL;
    if (at) { // The line that starts the declaration
      start = line_start(file, at);
      while (start > file->text && isspace((unsigned char)*start))
        start = line_start(file, start - 1);
    }
    if (count && start != form) {
      add_item(references, reference(file, first, count,
                                     form_head(file, form - 1), form));
      count = 0;
    }
    if (!at)
      break;
    const char *found = at, *stop = name_end(file, start);
    at += length;
    form = start;
    if ((found > file->text && name_char(found[-1], false)) ||
        (at < file->end && name_char(*at, false)) ||
        (!declaring_word(start, stop) && !same(start, stop, "instance")) ||
        memchr(line_start(file, found), ';',
               (size_t)(found - line_start(file, found))) ||
        (found < line_end(file, start) && declares(file, stop, name)))
      continue;
    if (count++ == 0)
      first = found;
  }
}

/* C uses a Lisp function by its name, in a string. */
static void c_references(const File *file, const char *name,
                         Items *references) {
  char quoted[512];
  int length = snprintf(quoted, sizeof(quoted), "\"%s\"", name);
  if (length >= (int)sizeof(quoted))
    return;
  const char *form = NULL, *first = NULL, *at = file->text;
  int count = 0;
  for (bool more = true; more;) {
    at = memmem(at, (size_t)(file->end - at), quoted, (size_t)length);
    more = at != NULL;
    const char *start = NULL;
    if (at) { // The line that starts the function
      start = line_start(file, at);
      while (start > file->text && !isalpha((unsigned char)*start))
        start = line_start(file, start - 1);
    }
    if (count && start != form) {
      const char *stop = form;
      while (stop < file->end && !strchr("({=;\n", *stop))
        stop++;
      const char *word = stop;
      while (word > form && !name_char(word[-1], true))
        word--;
      while (word > form && name_char(word[-1], true))
        word--;
      char head[256];
      snprintf(head, sizeof(head), "%.*s", (int)(name_end(file, word) - word),
               word);
      add_item(references,
               reference(file, first, count, lisp_string(head), form));
      count = 0;
    }
    if (!at)
      break;
    form = start;
    const char *open = enclosing_bracket(file, at), *head = open;
    while (head && head > file->text && name_char(head[-1], true))
      head--;
    /* Not what gives it its name */
    bool defines = open && ((*open == '{' && open + 1 == at) ||
                            contains_word(head, open, "define") ||
                            contains_word(head, open, "register"));
    if (!defines && count++ == 0)
      first = at + 1;
    at += length;
  }
}

/* (source-references NAME &optional DIRECTORIES)
 * The value is a list of (FILE REFERENCE...), with REFERENCE as above. */
static Lisp source_references(Lisp symbol, Lisp directories) {
  const char *name = name_argument("source-references", symbol);
  Files files = {0};
  open_files(&files, directories);
  Definition found = {0};
  bool in_core;
  /* The library of Monad uses its own functions, and is of no interest for
   * others.  This adds it if it has to. */
  if (*name && !find_definition(&files, name, KIND_FUNCTION, &found, &in_core))
    find_definition(&files, name, KIND_VARIABLE, &found, &in_core);
  Items all = {0};
  for (size_t i = 0; *name && i < files.count; i++) {
    Items references = {0};
    const File *file = &files.files[i];
    (file->c ? c_references : lisp_references)(file, name, &references);
    if (file->monad)
      monad_references(file, name, &references);
    if (references.count) {
      Lisp rest = list_of(references.items, references.count);
      Lisp path = lisp_string(file->path);
      add_item(&all, lisp_cons(path, rest));
      lisp_drop(&path);
      lisp_drop(&rest);
    }
    free(references.items);
  }
  Lisp result = list_of(all.items, all.count);
  free(all.items);
  close_files(&files);
  return result;
}

/// Aliases

static Lisp symbol_from(const char *start, const char *end) {
  char name[256];
  snprintf(name, sizeof(name), "%.*s", (int)(end - start), start);
  return lisp_symbol(name);
}

/* A symbol at AT, which may be quoted, or NULL. */
static const char *symbol_at(const File *file, const char *at,
                             const char **end) {
  at = skip_space(file, at);
  if (at < file->end && *at == '#')
    at++;
  if (at < file->end && *at == '\'')
    at++;
  *end = name_end(file, at);
  return *end > at ? at : NULL;
}

/* (source-aliases NAME): (ALIAS . FUNCTION) for each `(defalias 'ALIAS
 * 'FUNCTION)' and `(define ALIAS FUNCTION)' where NAME is one of the two */
static Lisp source_aliases(Lisp symbol) {
  const char *name = name_argument("source-aliases", symbol);
  size_t length = strlen(name);
  Files files = {0};
  open_files(&files, LISP_NIL);
  Items pairs = {0};
  for (size_t i = 0; length && i < files.count; i++) {
    const File *file = &files.files[i];
    const char *at = file->c ? NULL : file->text;
    while (at &&
           (at = memmem(at, (size_t)(file->end - at), name, length))) {
      const char *found = at;
      at += length;
      if (found == file->text || name_char(found[-1], false) ||
          (at < file->end && name_char(*at, false)))
        continue;
      const char *start = line_start(file, found), *ends[2];
      bool plain = file->end - start > 8 && memcmp(start, "(define ", 8) == 0;
      if (!plain &&
          (file->end - start <= 10 || memcmp(start, "(defalias ", 10) != 0))
        continue;
      const char *alias = symbol_at(file, start + (plain ? 8 : 10), &ends[0]);
      const char *function = alias ? symbol_at(file, ends[0], &ends[1]) : NULL;
      if (!function || (found != alias && found != function) ||
          isdigit((unsigned char)*function) ||
          (plain && (ends[1] == file->end || *ends[1] != ')')))
        continue;
      Lisp names[] = {symbol_from(alias, ends[0]),
                      symbol_from(function, ends[1])};
      add_item(&pairs, lisp_cons(names[0], names[1]));
      lisp_drop(&names[0]);
      lisp_drop(&names[1]);
    }
  }
  Lisp result = list_of(pairs.items, pairs.count);
  free(pairs.items);
  close_files(&files);
  return result;
}

/* The byte in TEXT after COUNT characters. */
static const char *after_characters(const char *text, const char *end,
                                    size_t count) {
  while (text < end && count > 0) {
    text++;
    while (text < end && ((unsigned char)*text & 0xC0) == 0x80)
      text++;
    count--;
  }
  return text;
}

/* (source-text FILE START END): the characters from START to END */
static Lisp source_text(Lisp name, Lisp start, Lisp end) {
  if (!lisp_is_string(name))
    lisp_wrong_type_arg("source-text", 1, name);
  size_t first = lisp_to_size_t(start), last = lisp_to_size_t(end);
  Files files = {0};
  Buffer *buffer =
      *lisp_c_string(name) == '/' ? NULL : get_buffer(lisp_c_string(name));
  if (buffer)
    add_buffer(&files, buffer, lisp_c_string(name));
  else
    add_file(&files, lisp_c_string(name));
  if (!files.count)
    lisp_errorf("source-text", "Cannot read %s", lisp_c_string(name));
  const File *file = files.files;
  const char *from = after_characters(file->text, file->end, first);
  const char *to =
      after_characters(from, file->end, last > first ? last - first : 0);
  Lisp text = lisp_string_n(from, (size_t)(to - from));
  close_files(&files);
  return text;
}

void source_index_init(void) {
  lisp_c_define_gsubr("source-aliases", 1, 0, 0, source_aliases);
  lisp_c_define_gsubr("source-text", 3, 0, 0, source_text);
  lisp_c_define_gsubr("source-definition", 2, 1, 0, source_definition);
  lisp_c_define_gsubr("source-references", 1, 1, 0, source_references);
}
