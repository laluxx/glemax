#include "string_props.h"

#include "monad/embed.h"
#include "monad_image.h"
#include "buffer.h"
#include "faces.h"
#include "rope.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/// Where they are

typedef struct Shared {
  int references;
  char *text; // To notice that an address is used for another string
  size_t characters;
  TextPropStore store;
} Shared;

typedef struct Entry {
  const char *address;
  Shared *shared;
  struct Entry *next;
  bool host; // Its release is told
} Entry;

enum { BUCKETS = 1 << 12, COPIES = 256, COMPILED = 1 << 16 };

static Entry *buckets[BUCKETS];
static size_t entry_count;

/* Nobody tells when compiled code drops a string, so the oldest are. */
static const char *compiled[COMPILED];
static size_t compiled_next;

/* The last strings passed on, for properties given to a copy. */
static struct {
  const char *from, *to;
} copies[COPIES];
static size_t copy_next;

static Entry **bucket(const char *address) {
  uint64_t hash = (uint64_t)(uintptr_t)address * UINT64_C(0x9E3779B97F4A7C15);
  return &buckets[hash >> 52];
}

static void release(Shared *shared) {
  if (--shared->references)
    return;
  textprop_store_free(&shared->store);
  free(shared->text);
  free(shared);
}

static void forget(const char *address) {
  if (!entry_count)
    return;
  for (Entry **link = bucket(address); *link; link = &(*link)->next)
    if ((*link)->address == address) {
      Entry *entry = *link;
      *link = entry->next;
      release(entry->shared);
      free(entry);
      entry_count--;
      return;
    }
}

static Shared *find(const char *address) {
  if (!entry_count)
    return NULL;
  for (Entry *entry = *bucket(address); entry; entry = entry->next)
    if (entry->address == address)
      return strcmp(entry->shared->text, address) == 0 ? entry->shared : NULL;
  return NULL;
}

static void attach(const char *address, Shared *shared, bool host) {
  shared->references++; // Before a release of the same
  forget(address);
  Entry *entry = malloc(sizeof(*entry));
  if (!entry)
    abort();
  Entry **first = bucket(address);
  *entry = (Entry){address, shared, *first, host};
  *first = entry;
  entry_count++;
  if (!host) {
    const char **slot = &compiled[compiled_next++ % COMPILED];
    if (*slot && *slot != address)
      forget(*slot);
    *slot = address;
  }
}

/// Copies

static void note_copy(const char *from, const char *to, bool host) {
  if (!from || !to || from == to)
    return;
  size_t at = copy_next++ % COPIES;
  copies[at].from = from;
  copies[at].to = to;
  if (!entry_count)
    return;
  Shared *shared = find(from);
  if (shared)
    attach(to, shared, host);
  else
    forget(to);
}

void string_props_share(const char *from, const char *to) {
  note_copy(from, to, true);
}

static void string_boxed(const char *from, const char *to) {
  note_copy(from, to, false);
}

void string_props_init(void) {
  glemax_monad_image_watch_strings(string_boxed);
  monad_string_released = forget;
}

/// Use

static Buffer scratch;
static Shared *opened;

static Shared *create(const char *text) {
  Shared *shared = calloc(1, sizeof(*shared));
  if (!shared || !(shared->text = strdup(text)))
    abort();
  shared->characters = lisp_string_characters(text, strlen(text));
  textprop_store_init(&shared->store);
  /* What it was copied from is the same string. */
  const char *address = text;
  attach(address, shared, true);
  for (size_t i = 1; i <= COPIES && i <= copy_next; i++) {
    size_t at = (copy_next - i) % COPIES;
    if (copies[at].to == address) {
      address = copies[at].from;
      attach(address, shared, false);
    }
  }
  return shared;
}

Buffer *string_props_open(Lisp string, bool make) {
  const char *text = lisp_c_string(string);
  Shared *shared = find(text);
  if (!shared && make)
    shared = create(text);
  if (!shared)
    return NULL;
  opened = shared;
  scratch.props = shared->store;
  textprop_string_length = shared->characters;
  return &scratch;
}

void string_props_close(void) {
  opened->store = scratch.props;
  opened = NULL;
}

bool string_props_any(Lisp string) {
  Shared *shared = entry_count ? find(lisp_c_string(string)) : NULL;
  return shared && shared->store.count;
}

static void apply(Buffer *buffer, size_t at, const TextPropSpan *spans,
                  size_t count) {
  for (size_t i = 0; i < count; i++)
    for (PropValue *p = spans[i].props; p; p = p->next)
      put_text_property(buffer, at + spans[i].start, at + spans[i].end, p->key,
                        p->value);
}

static bool taken(Lisp from, size_t start, size_t end, TextPropSpan **spans,
                  size_t *count) {
  if (!string_props_any(from))
    return false;
  bool ok = textprop_copy_range(string_props_open(from, false), start, end,
                                spans, count);
  string_props_close();
  return ok && *count;
}

void string_props_copy(Lisp from, size_t start, size_t end, Lisp to,
                       size_t at) {
  TextPropSpan *spans;
  size_t count;
  if (!taken(from, start, end, &spans, &count))
    return;
  apply(string_props_open(to, true), at, spans, count);
  string_props_close();
  textprop_free_spans(spans, count);
}

void string_props_insert(Lisp from, Buffer *buffer, size_t at) {
  TextPropSpan *spans;
  size_t count;
  if (!taken(from, 0, SIZE_MAX, &spans, &count))
    return;
  apply(buffer, at, spans, count);
  textprop_free_spans(spans, count);
}

void string_props_take(Buffer *buffer, size_t start, size_t end, Lisp to) {
  TextPropSpan *spans;
  size_t count;
  if (!textprop_copy_range(buffer, start, end, &spans, &count) || !count)
    return;
  static Lisp face;
  lisp_cached_symbol(&face, "face");
  bool any = false;
  for (size_t i = 0; i < count && !any; i++)
    any = spans[i].props || spans[i].face_id > 0;
  if (any) {
    Buffer *properties = string_props_open(to, true);
    for (size_t i = 0; i < count; i++) {
      const char *name =
          spans[i].face_id > 0 ? face_name_from_id(spans[i].face_id) : NULL;
      if (name && *name) { // Of the syntax; a property goes over it
        Lisp symbol = lisp_symbol(name);
        put_text_property(properties, spans[i].start, spans[i].end, face,
                          symbol);
        lisp_drop(&symbol);
      }
    }
    apply(properties, 0, spans, count);
    string_props_close();
  }
  textprop_free_spans(spans, count);
}
