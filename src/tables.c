#define _GNU_SOURCE
#include "tables.h"
#include "keymaps.h"
#include "lisp_internal.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>

/* The list of ITEMS, which are released, before TAIL. */
static Lisp list_from(LispVec *items, Lisp tail) {
  Lisp list = lisp_own(tail);
  while (items->count) {
    Lisp item = items->items[--items->count];
    Lisp longer = lisp_cons(item, list);
    lisp_drop(&item);
    lisp_drop(&list);
    list = longer;
  }
  lisp_vec_free(items);
  return list;
}

/// Vectors

Lisp vector_create(size_t count, Lisp const *items) {
  Vector *vector = malloc(sizeof(*vector) + count * sizeof(Lisp));
  if (!vector)
    abort();
  vector->count = count;
  vector->record = false;
  for (size_t i = 0; i < count; i++)
    vector->items[i] = items ? items[i] : lisp_own(LISP_NIL);
  return lisp_intern_host_ref("vector", vector, 1);
}

Vector *vector_of(Lisp value) {
  return value && lisp_is_host_ref(value, "vector")
             ? lisp_foreign_object_ref(value, 0)
             : NULL;
}

bool lisp_is_vector(Lisp value) { return vector_of(value) != NULL; }
size_t lisp_c_vector_length(Lisp value) { return vector_of(value)->count; }
Lisp lisp_c_vector_ref(Lisp value, size_t index) {
  return lisp_own(vector_of(value)->items[index]);
}

bool vector_equal(Lisp a, Lisp b) {
  Vector *left = vector_of(a), *right = vector_of(b);
  if (!left || !right || left->count != right->count)
    return false;
  if (left == right)
    return true;
  static int depth;
  if (depth >= 200) {
    depth = 0;
    lisp_misc_error("equal", "Stack overflow in equal", LISP_NIL);
  }
  depth++;
  bool same = left->record == right->record;
  for (size_t i = 0; same && i < left->count; i++)
    same = lisp_equal(left->items[i], right->items[i]);
  depth--;
  return same;
}

static Lisp vector(Lisp list) {
  LispVec items = {0};
  for (; lisp_is_cons(list); list = lisp_cdr_borrowed(list))
    lisp_vec_push(&items, lisp_own(lisp_car_borrowed(list)));
  Lisp result = vector_create(items.count, items.items);
  free(items.items);
  return result;
}

static Lisp as_record(Lisp result) {
  vector_of(result)->record = true;
  return result;
}

static Lisp record(Lisp items) { return as_record(vector(items)); }

/* Its argument; the compiler does not look through this. */
static Lisp value_itself(Lisp value) { return lisp_own(value); }

static Lisp recordp(Lisp value) {
  Vector *it = vector_of(value);
  return lisp_bool(it && it->record);
}

static int64_t index_of(const char *function, Lisp array, Lisp index,
                        size_t count) {
  if (!lisp_is_int(index))
    lisp_wrong_type_arg(function, 2, index);
  int64_t at = lisp_c_int(index);
  if (at < 0 || (size_t)at >= count)
    lisp_throw("args-out-of-range", lisp_list2(array, index));
  return at;
}

static Lisp make_vector(Lisp count, Lisp value) {
  if (!lisp_is_int(count) || lisp_c_int(count) < 0)
    lisp_wrong_type_arg("make-vector", 1, count);
  Lisp result = vector_create((size_t)lisp_c_int(count), NULL);
  Vector *vector = vector_of(result);
  for (size_t i = 0; i < vector->count; i++)
    lisp_ref(&vector->items[i], value);
  return result;
}

static Lisp aref(Lisp array, Lisp index) {
  Vector *vector = vector_of(array);
  if (vector)
    return lisp_own(
        vector->items[index_of("aref", array, index, vector->count)]);
  if (!lisp_is_string(array))
    lisp_wrong_type_arg("aref", 1, array);
  const char *text = lisp_c_string(array);
  size_t length = lisp_string_length(array);
  int64_t at = index_of("aref", array, index,
                        lisp_string_characters(text, length));
  Lisp after = lisp_int(at + 1);
  Lisp character = lisp_substring(array, index, after);
  lisp_drop(&after);
  uint32_t code = 0;
  const unsigned char *bytes = (const unsigned char *)lisp_c_string(character);
  int more = bytes[0] >= 0xf0 ? 3 : bytes[0] >= 0xe0 ? 2 : bytes[0] >= 0xc0;
  code = more ? bytes[0] & (0x3fu >> more) : bytes[0];
  for (int i = 1; i <= more; i++)
    code = code << 6 | (bytes[i] & 0x3fu);
  lisp_drop(&character);
  return lisp_int(code);
}

static Lisp aset(Lisp array, Lisp index, Lisp value) {
  Vector *vector = vector_of(array);
  if (!vector)
    lisp_wrong_type_arg("aset", 1, array);
  lisp_ref(&vector->items[index_of("aset", array, index, vector->count)],
           value);
  return lisp_own(value);
}

static Lisp vectorp(Lisp value) {
  Vector *it = vector_of(value);
  return lisp_bool(it && !it->record);
}

/// Hash tables

typedef struct Entry {
  Lisp key, value; /* NULL if removed */
  uint32_t hash;
  int next; /* In its bucket, or -1 */
} Entry;

/* The entries are in the order in which they were added. */
typedef struct HashTable {
  Entry *entries;
  int *buckets;
  int used, capacity, live;
  bool equal; /* Compares with `equal', not `eq' */
} HashTable;

static HashTable *table_of(const char *function, int position, Lisp value) {
  HashTable *table = value && lisp_is_host_ref(value, "hash-table")
                         ? lisp_foreign_object_ref(value, 0)
                         : NULL;
  if (!table)
    lisp_wrong_type_arg(function, position, value);
  return table;
}

/* Equal keys have the same number, so that it does for `eq', too. */
static uint32_t hash_of(Lisp key, int depth) {
  uint32_t hash = 17;
  if (lisp_nil_p(key))
    return hash;
  if (lisp_is_int(key)) {
    uint64_t number = (uint64_t)lisp_c_int(key) * 0x9e3779b97f4a7c15u;
    return (uint32_t)(number >> 32);
  }
  if (lisp_is_symbol(key) || lisp_is_string(key)) {
    const char *text =
        lisp_is_symbol(key) ? lisp_symbol_name(key) : lisp_c_string(key);
    for (; *text; text++)
      hash = hash * 31 + (unsigned char)*text;
    return hash * 0x9e3779b1u;
  }
  if (depth < 4)
    for (int i = 0; i < 16 && lisp_is_cons(key);
         i++, key = lisp_cdr_borrowed(key))
      hash = hash * 31 + hash_of(lisp_car_borrowed(key), depth + 1);
  return hash;
}

static bool same_key(const HashTable *table, Lisp a, Lisp b) {
  return table->equal ? lisp_equal(a, b) : lisp_eq(a, b);
}

static int *bucket_of(const HashTable *table, uint32_t hash) {
  return &table->buckets[hash % (uint32_t)table->capacity];
}

static Entry *find_entry(const HashTable *table, Lisp key) {
  if (!table->capacity)
    return NULL;
  uint32_t hash = hash_of(key, 0);
  for (int at = *bucket_of(table, hash); at >= 0; at = table->entries[at].next) {
    Entry *entry = &table->entries[at];
    if (entry->key && entry->hash == hash && same_key(table, entry->key, key))
      return entry;
  }
  return NULL;
}

/* Make room for one more entry, without the removed ones. */
static void make_room(HashTable *table) {
  if (table->used < table->capacity)
    return;
  int capacity = table->live * 2 < 8 ? 8 : table->live * 2;
  Entry *entries = malloc((size_t)capacity * sizeof(*entries));
  int *buckets = malloc((size_t)capacity * sizeof(*buckets));
  if (!entries || !buckets)
    abort();
  int used = 0;
  for (int i = 0; i < table->used; i++)
    if (table->entries[i].key)
      entries[used++] = table->entries[i];
  free(table->entries);
  free(table->buckets);
  table->entries = entries;
  table->buckets = buckets;
  table->capacity = capacity;
  table->used = used;
  for (int i = 0; i < capacity; i++)
    buckets[i] = -1;
  for (int i = 0; i < used; i++) {
    int *bucket = bucket_of(table, entries[i].hash);
    entries[i].next = *bucket;
    *bucket = i;
  }
}

static Lisp create_table(bool equal) {
  HashTable *table = calloc(1, sizeof(*table));
  if (!table)
    abort();
  table->equal = equal;
  return lisp_intern_host_ref("hash-table", table, 1);
}

Lisp lisp_make_hash_table(Lisp size) {
  (void)size;
  return create_table(false);
}

/* (make-hash-table [:test TEST] [:size SIZE]...) */
static Lisp make_hash_table(Lisp options) {
  bool equal = false;
  for (; lisp_is_cons(options) && lisp_is_cons(lisp_cdr_borrowed(options));
       options = lisp_cdr_borrowed(lisp_cdr_borrowed(options))) {
    Lisp key = lisp_car_borrowed(options);
    Lisp value = lisp_car_borrowed(lisp_cdr_borrowed(options));
    if (lisp_is_symbol(key) && strcmp(lisp_symbol_name(key), ":test") == 0)
      equal = lisp_is_symbol(value) &&
              strcmp(lisp_symbol_name(value), "eq") != 0 &&
              strcmp(lisp_symbol_name(value), "eql") != 0;
  }
  return create_table(equal);
}

Lisp lisp_hashq_ref(Lisp table, Lisp key, Lisp fallback) {
  Entry *entry = find_entry(table_of("gethash", 2, table), key);
  return lisp_own(entry ? entry->value : fallback ? fallback : LISP_NIL);
}

void lisp_hashq_set_x(Lisp object, Lisp key, Lisp value) {
  HashTable *table = table_of("puthash", 3, object);
  Entry *entry = find_entry(table, key);
  if (entry) {
    lisp_ref(&entry->value, value);
    return;
  }
  make_room(table);
  uint32_t hash = hash_of(key, 0);
  int *bucket = bucket_of(table, hash);
  table->entries[table->used] =
      (Entry){lisp_own(key), lisp_own(value), hash, *bucket};
  *bucket = table->used++;
  table->live++;
}

static Lisp gethash(Lisp key, Lisp table, Lisp standard) {
  return lisp_hashq_ref(table, key, standard);
}
static Lisp puthash(Lisp key, Lisp value, Lisp table) {
  lisp_hashq_set_x(table, key, value);
  return lisp_own(value);
}

static Lisp remhash(Lisp key, Lisp object) {
  HashTable *table = table_of("remhash", 2, object);
  Entry *entry = find_entry(table, key);
  if (entry) {
    lisp_drop(&entry->key); /* Which leaves it in its bucket */
    lisp_drop(&entry->value);
    entry->key = entry->value = NULL;
    table->live--;
  }
  return lisp_own(LISP_NIL);
}

static Lisp clrhash(Lisp object) {
  HashTable *table = table_of("clrhash", 1, object);
  for (int i = 0; i < table->used; i++)
    if (table->entries[i].key) {
      lisp_drop(&table->entries[i].key);
      lisp_drop(&table->entries[i].value);
    }
  free(table->entries);
  free(table->buckets);
  *table = (HashTable){.equal = table->equal};
  return lisp_own(object);
}

/* The entries as ((KEY . VALUE)...). */
static Lisp hash_table_to_alist(Lisp object) {
  HashTable *table = table_of("hash-table-to-alist", 1, object);
  Lisp list = lisp_own(LISP_NIL);
  for (int i = table->used; i-- > 0;)
    if (table->entries[i].key) {
      Lisp pair = lisp_cons(table->entries[i].key, table->entries[i].value);
      Lisp longer = lisp_cons(pair, list);
      lisp_drop(&pair);
      lisp_drop(&list);
      list = longer;
    }
  return list;
}

bool lisp_hash_table_has(Lisp object, const char *name, bool ignore_case) {
  HashTable *table = table_of("test-completion", 2, object);
  for (int i = 0; i < table->used; i++) {
    Lisp key = table->entries[i].key;
    const char *text = !key                 ? NULL
                       : lisp_is_string(key) ? lisp_c_string(key)
                       : lisp_is_symbol(key) ? lisp_symbol_name(key)
                                             : NULL;
    if (text && (ignore_case ? strcasecmp(text, name) : strcmp(text, name)) == 0)
      return true;
  }
  return false;
}

/* The keys that PREDICATE accepts with their values; all if that is nil. */
Lisp lisp_hash_table_keys(Lisp object, Lisp predicate) {
  Lisp pairs = lisp_is_true(predicate) ? hash_table_to_alist(object) : NULL;
  LispVec keys = {0};
  for (Lisp at = pairs; pairs && lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    Lisp arguments[] = {lisp_car_borrowed(pair), lisp_cdr_borrowed(pair)};
    Lisp accepted = lisp_call(predicate, 2, arguments);
    if (lisp_is_true(accepted))
      lisp_vec_push(&keys, lisp_own(arguments[0]));
    lisp_drop(&accepted);
  }
  if (pairs) {
    lisp_drop(&pairs);
  } else {
    HashTable *table = table_of("all-completions", 2, object);
    for (int i = 0; i < table->used; i++)
      if (table->entries[i].key)
        lisp_vec_push(&keys, lisp_own(table->entries[i].key));
  }
  return list_from(&keys, LISP_NIL);
}

/* FUNCTION may change the table. */
Lisp lisp_hash_map_to_list(Lisp function, Lisp table) {
  Lisp called = lisp_called_function("maphash", function);
  Lisp pairs = hash_table_to_alist(table);
  LispVec results = {0};
  for (Lisp at = pairs; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    Lisp arguments[] = {lisp_car_borrowed(pair), lisp_cdr_borrowed(pair)};
    lisp_vec_push(&results, lisp_call(called, 2, arguments));
  }
  lisp_drop(&pairs);
  lisp_drop(&called);
  return list_from(&results, LISP_NIL);
}

static Lisp maphash(Lisp function, Lisp table) {
  Lisp results = lisp_hash_map_to_list(function, table);
  lisp_drop(&results);
  return lisp_own(LISP_NIL);
}

static Lisp hash_table_count(Lisp table) {
  return lisp_int(table_of("hash-table-count", 1, table)->live);
}
static Lisp hash_table_p(Lisp value) {
  return lisp_bool(value && lisp_is_host_ref(value, "hash-table"));
}

static Lisp copy_hash_table(Lisp object) {
  HashTable *table = table_of("copy-hash-table", 1, object);
  Lisp copy = create_table(table->equal);
  for (int i = 0; i < table->used; i++)
    if (table->entries[i].key)
      lisp_hashq_set_x(copy, table->entries[i].key, table->entries[i].value);
  return copy;
}

/// Sequences, of which Monad's own functions know only lists and strings

static Lisp sequence_length(Lisp sequence) {
  if (lisp_is_vector(sequence))
    return lisp_from_size_t(lisp_c_vector_length(sequence));
  if (lisp_is_string(sequence))
    return lisp_from_size_t(lisp_string_characters(
        lisp_c_string(sequence), lisp_string_length(sequence)));
  int64_t count = 0;
  for (; lisp_is_cons(sequence); sequence = lisp_cdr_borrowed(sequence))
    count++;
  if (lisp_is_true(sequence))
    lisp_wrong_type_arg("length", 1, sequence);
  return lisp_int(count);
}

static void push_elements(LispVec *items, const char *function, int position,
                          Lisp sequence) {
  if (lisp_is_keymap(sequence)) /* A list in Emacs; nobody wants its parts */
    return;
  if (lisp_is_vector(sequence)) {
    for (size_t i = 0; i < lisp_c_vector_length(sequence); i++)
      lisp_vec_push(items, lisp_c_vector_ref(sequence, i));
  } else if (lisp_is_string(sequence)) {
    Lisp length = sequence_length(sequence);
    for (int64_t i = 0; i < lisp_c_int(length); i++) {
      Lisp index = lisp_int(i);
      lisp_vec_push(items, aref(sequence, index));
      lisp_drop(&index);
    }
    lisp_drop(&length);
  } else {
    for (; lisp_is_cons(sequence); sequence = lisp_cdr_borrowed(sequence))
      lisp_vec_push(items, lisp_own(lisp_car_borrowed(sequence)));
    if (lisp_is_true(sequence)) { // The false of Monad is no element either
      lisp_vec_free(items);
      lisp_wrong_type_arg(function, position, sequence);
    }
  }
}

static Lisp append(Lisp sequences) {
  LispVec items = {0};
  int position = 1;
  if (lisp_nil_p(sequences))
    return lisp_own(LISP_NIL);
  for (; lisp_is_cons(lisp_cdr_borrowed(sequences));
       sequences = lisp_cdr_borrowed(sequences))
    push_elements(&items, "append", position++, lisp_car_borrowed(sequences));
  return list_from(&items, lisp_car_borrowed(sequences));
}

/* (cons* A B TAIL) is (A B . TAIL). */
static Lisp cons_all(Lisp items) {
  LispVec all = {0};
  for (; lisp_is_cons(lisp_cdr_borrowed(items));
       items = lisp_cdr_borrowed(items))
    lisp_vec_push(&all, lisp_own(lisp_car_borrowed(items)));
  return list_from(&all, lisp_car_borrowed(items));
}

static Lisp vconcat(Lisp sequences) {
  LispVec items = {0};
  for (int position = 1; lisp_is_cons(sequences);
       sequences = lisp_cdr_borrowed(sequences))
    push_elements(&items, "vconcat", position++, lisp_car_borrowed(sequences));
  Lisp result = vector_create(items.count, items.items);
  free(items.items);
  return result;
}

static Lisp symbolp(Lisp object) {
  return lisp_bool(lisp_is_symbol(object) || lisp_nil_p(object) ||
                   lisp_is_eq(object, LISP_T));
}
static Lisp always(Lisp arguments) {
  (void)arguments;
  return lisp_own(LISP_T);
}

/* `car' of what is no list is an error. */
static Lisp first(Lisp list) {
  if (!lisp_nil_p(list) && !lisp_is_cons(list))
    lisp_wrong_type_arg("car", 1, list);
  return lisp_own(lisp_nil_p(list) ? LISP_NIL : lisp_car_borrowed(list));
}
static Lisp rest(Lisp list) {
  if (lisp_is_keymap(list))
    return lisp_own(LISP_NIL);
  if (!lisp_nil_p(list) && !lisp_is_cons(list))
    lisp_wrong_type_arg("cdr", 1, list);
  return lisp_own(lisp_nil_p(list) ? LISP_NIL : lisp_cdr_borrowed(list));
}

static Lisp equal(Lisp a, Lisp b) { return lisp_bool(lisp_equal(a, b)); }

/// Printing

char *table_describe(Lisp value, bool display) {
  char *text = NULL;
  size_t size = 0;
  Vector *vector = vector_of(value);
  if (!vector) {
    if (!lisp_is_host_ref(value, "hash-table"))
      return NULL;
    HashTable *table = lisp_foreign_object_ref(value, 0);
    return asprintf(&text, "#<hash-table %s %d/%d>",
                    table->equal ? "equal" : "eq", table->live,
                    table->capacity) < 0
               ? NULL
               : text;
  }
  /* What is being printed already, as an outer part, is a number. */
  enum { DEEPEST = 200 };
  static const Vector *outer[DEEPEST];
  static int depth;
  for (int i = 0; i < depth; i++)
    if (outer[i] == vector)
      return asprintf(&text, "#%d", i) < 0 ? NULL : text;
  if (depth == DEEPEST)
    return strdup("...");
  FILE *out = open_memstream(&text, &size);
  if (!out)
    return NULL;
  outer[depth++] = vector;
  fputs(vector->record ? "#s(" : "[", out);
  for (size_t i = 0; i < vector->count; i++) {
    char *item = display ? lisp_display_to_string(vector->items[i])
                         : lisp_write_to_string(vector->items[i]);
    fprintf(out, "%s%s", i ? " " : "", item);
    free(item);
  }
  depth--;
  fputc(vector->record ? ')' : ']', out);
  fclose(out);
  return text;
}

void init_table_bindings(void) {
  static const struct {
    const char *name;
    int required, optional, rest;
    void *function;
  } functions[] = {
      {"vector", 0, 0, 1, vector},
      {"make-vector", 2, 0, 0, make_vector},
      {"record", 0, 0, 1, record},
      {"recordp", 1, 0, 0, recordp},
      {"elisp--value", 1, 0, 0, value_itself},
      {"vectorp", 1, 0, 0, vectorp},
      {"aref", 2, 0, 0, aref},
      {"aset", 3, 0, 0, aset},
      {"vconcat", 0, 0, 1, vconcat},
      {"make-hash-table", 0, 0, 1, make_hash_table},
      {"gethash", 2, 1, 0, gethash},
      {"puthash", 3, 0, 0, puthash},
      {"remhash", 2, 0, 0, remhash},
      {"clrhash", 1, 0, 0, clrhash},
      {"maphash", 2, 0, 0, maphash},
      {"hash-table-count", 1, 0, 0, hash_table_count},
      {"hash-table-p", 1, 0, 0, hash_table_p},
      {"hash-table-to-alist", 1, 0, 0, hash_table_to_alist},
      {"copy-hash-table", 1, 0, 0, copy_hash_table},
      {"cons*", 0, 0, 1, cons_all},
      {"elisp--length", 1, 0, 0, sequence_length},
      {"elisp--append", 0, 0, 1, append},
      {"elisp--symbolp", 1, 0, 0, symbolp},
      {"elisp--always", 0, 0, 1, always},
      {"elisp--car", 1, 0, 0, first},
      {"elisp--cdr", 1, 0, 0, rest},
      {"elisp--equal", 2, 0, 0, equal},
  };
  for (size_t i = 0; i < sizeof(functions) / sizeof(*functions); i++)
    lisp_c_define_gsubr(functions[i].name, functions[i].required,
                        functions[i].optional, functions[i].rest,
                        functions[i].function);
}
