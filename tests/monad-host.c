#include "monad_host.h"

#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

static int track_allocations;
static size_t hot_call_allocations;

void *__real_malloc(size_t size);
void *__real_calloc(size_t count, size_t size);
void *__real_realloc(void *pointer, size_t size);

void *__wrap_malloc(size_t size) {
  if (track_allocations)
    hot_call_allocations++;
  return __real_malloc(size);
}

void *__wrap_calloc(size_t count, size_t size) {
  if (track_allocations)
    hot_call_allocations++;
  return __real_calloc(count, size);
}

void *__wrap_realloc(void *pointer, size_t size) {
  if (track_allocations)
    hot_call_allocations++;
  return __real_realloc(pointer, size);
}

static const monad_abi_type_t wrong_identity_parameters[] = {MONAD_ABI_F64};
static const monad_abi_signature_t wrong_identity_signature = {
    sizeof(wrong_identity_signature),
    MONAD_NATIVE_ABI_VERSION,
    MONAD_ABI_C,
    MONAD_ABI_I64,
    wrong_identity_parameters,
    1};

int main(void) {
  GlemaxMonadHost host = {0};
  monad_error_t error = {0};
  monad_source_result_t *result = NULL;
  monad_i64_function_t identity = NULL;

  assert(glemax_monad_open(&host, &error));
  assert(glemax_monad_load_string(
      &host, "memory://glemax-monad-host.mon",
      "(module Main)\n"
      "(define (identity [value : Int] -> Int) value)\n",
      &result, &error));
  assert(result && monad_source_result_is_valid(result));
  assert(monad_source_result_is_published(result));
  assert(monad_source_result_native_export_count(result) == 1);
  const monad_source_native_export_t *export =
      monad_source_result_native_export_at(result, 0);
  assert(export && export->struct_size == sizeof(*export));
  assert(strcmp(export->name, "identity") == 0);
  assert(export->signature.abi_version == MONAD_NATIVE_ABI_VERSION);
  assert(export->signature.calling_convention == MONAD_ABI_C);
  assert(export->signature.result == MONAD_ABI_I64);
  assert(export->signature.parameter_count == 1);
  assert(export->signature.parameters[0] == MONAD_ABI_I64);
  assert(export->qtt_certificate_fingerprint != 0);
  assert(monad_source_result_native_export_at(result, 1) == NULL);
  monad_source_result_destroy(result);

  assert(glemax_monad_find_i64(&host, "identity", &identity, &error));
  track_allocations = 1;
  for (int64_t input = -50; input <= 50; ++input)
    assert(identity(input) == input);
  track_allocations = 0;
  /* Resolution is cold; the measured calls are only typed function-pointer
   * invocations, so any observed allocation would be a consumer-visible ABI
   * regression on this closed scalar path. */
  assert(hot_call_allocations == 0);

  monad_native_handle_t *wrong_handle = (monad_native_handle_t *)(uintptr_t)1;
  assert(monad_find_native_handle(host.runtime, "identity",
                                  &wrong_identity_signature, &wrong_handle,
                                  &error) == MONAD_ERROR_SIGNATURE_MISMATCH);
  assert(wrong_handle == NULL);

  monad_value_t *procedure =
      glemax_monad_i64_procedure(&host, "identity", &error);
  assert(procedure);
  monad_value_t *argument = NULL;
  assert(monad_value_make_i64(host.space, 41, &argument, &error) == MONAD_OK);
  monad_value_t *arguments[] = {argument};
  monad_value_t *value = NULL;
  assert(monad_value_call(host.space, procedure, 1, arguments, &value,
                          &error) == MONAD_OK);
  int64_t result_value = 0;
  assert(monad_value_as_i64(value, &result_value, &error) == MONAD_OK);
  assert(result_value == 41);
  monad_value_release(value);
  monad_value_release(procedure);

  assert(glemax_monad_define_i64_procedure(
      &host, "identity", "identity-command", "Identity command.", &error));
  monad_dynamic_binding_t *binding = NULL;
  assert(monad_dynamic_find(host.space, "identity-command", &binding, &error) ==
         MONAD_OK);
  monad_value_t *named_procedure = NULL;
  assert(monad_dynamic_binding_get_function(binding, &named_procedure,
                                            &error) == MONAD_OK);
  monad_value_t *named_result = NULL;
  assert(monad_dynamic_call_named(host.space, "identity-command", 1, arguments,
                                  &named_result, &error) == MONAD_OK);
  assert(monad_value_as_i64(named_result, &result_value, &error) == MONAD_OK);
  assert(result_value == 41);
  monad_value_release(named_result);
  monad_value_release(named_procedure);
  monad_value_release(argument);
  assert(glemax_monad_close(&host, &error));

  puts("glemax Monad host passed");
  return 0;
}
