#include "completion.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static size_t live, allocations;
static void *allocate(void *unused, size_t size) {
  (void)unused;
  void *p = malloc(size);
  if (p) {
    live++;
    allocations++;
  }
  return p;
}
static void deallocate(void *unused, void *p) {
  (void)unused;
  assert(live);
  live--;
  free(p);
}
static monad_status_t programmed(monad_object_space_t *space, size_t argc,
                                 monad_value_t *const *argv,
                                 monad_value_t **result, void *context,
                                 monad_error_t *error) {
  (void)context;
  assert(argc == 3);
  assert(monad_value_kind(argv[1]) == MONAD_VALUE_NIL);
  assert(monad_value_kind(argv[2]) == MONAD_VALUE_NIL);
  return monad_value_make_string(space, "command-", 8, result, error);
}
int main(void) {
  monad_runtime_config_t config;
  monad_runtime_config_init(&config);
  config.allocator.allocate = allocate;
  config.allocator.deallocate = deallocate;
  monad_error_t error = {0};
  monad_runtime_t *runtime = NULL;
  monad_thread_t *thread = NULL;
  monad_object_space_t *space = NULL;
  assert(monad_runtime_create(&config, &runtime, &error) == MONAD_OK);
  assert(monad_thread_attach(runtime, &thread, &error) == MONAD_OK);
  assert(monad_object_space_create(thread, &space, &error) == MONAD_OK);
  monad_value_t *table = monad_value_nil(space);
  for (size_t i = 0; i < 4096; i++) {
    char name[32];
    snprintf(name, sizeof(name), "command-%04zu", i);
    monad_value_t *item = NULL, *cell = NULL;
    assert(monad_value_make_string(space, name, strlen(name), &item, &error) ==
           MONAD_OK);
    assert(monad_value_cons(space, item, table, &cell, &error) == MONAD_OK);
    monad_value_release(item);
    monad_value_release(table);
    table = cell;
  }
  monad_value_t *pattern = NULL;
  assert(monad_value_make_string(space, "command-", 8, &pattern, &error) ==
         MONAD_OK);
  monad_value_t *invalid_result = NULL;
  assert(glemax_completion(space, (GlemaxCompletionAction)-1, pattern, table,
                           NULL, false, &invalid_result,
                           &error) == MONAD_ERROR_INVALID_ARGUMENT);
  assert(error.status == MONAD_ERROR_INVALID_ARGUMENT);
  assert(error.code && !strcmp(error.code, "MON-00300"));
  size_t baseline = live;
  for (int i = 0; i < 100; i++) {
    monad_value_t *result = NULL;
    size_t before = allocations;
    assert(glemax_completion(space, GLEMAX_COMPLETION_TRY, pattern, table, NULL,
                             false, &result, &error) == MONAD_OK);
    /* Only the returned prefix allocates: one value and its byte buffer. */
    assert(allocations - before == 2);
    const char *text;
    size_t length;
    assert(monad_value_bytes(result, &text, &length, &error) == MONAD_OK);
    assert(length == 8 && !memcmp(text, "command-", 8));
    monad_value_release(result);
    assert(live == baseline);
    assert(glemax_completion(space, GLEMAX_COMPLETION_ALL, pattern, table, NULL,
                             false, &result, &error) == MONAD_OK);
    size_t count = 0;
    for (const monad_value_t *p = result;
         monad_value_kind(p) == MONAD_VALUE_CONS;
         p = monad_value_cdr_borrowed(p))
      count++;
    assert(count == 4096);
    monad_value_release(result);
    assert(live == baseline);
  }
  monad_dynamic_procedure_descriptor_t descriptor;
  monad_dynamic_procedure_descriptor_init(&descriptor);
  descriptor.name = "programmed";
  descriptor.minimum_arity = descriptor.maximum_arity = 3;
  descriptor.function = programmed;
  monad_value_t *procedure = NULL, *result = NULL;
  assert(monad_value_make_procedure(space, &descriptor, &procedure, &error) ==
         MONAD_OK);
  assert(glemax_completion(space, GLEMAX_COMPLETION_TRY, pattern, procedure,
                           NULL, false, &result, &error) == MONAD_OK);
  monad_value_release(result);
  monad_value_release(procedure);
  assert(live == baseline);
  monad_value_release(pattern);
  monad_value_release(table);
  assert(monad_object_space_destroy(space, &error) == MONAD_OK);
  assert(monad_thread_detach(thread, &error) == MONAD_OK);
  assert(monad_runtime_destroy(runtime, &error) == MONAD_OK);
  assert(live == 0);
  puts("ok: completion results release completely; prefix scan allocates only "
       "its result");
  return 0;
}
