#ifndef GLEMAX_MONAD_HOST_H
#define GLEMAX_MONAD_HOST_H

#include <stdint.h>

#include <monad/monad.h>

typedef struct GlemaxMonadI64Procedure GlemaxMonadI64Procedure;

typedef struct GlemaxMonadHost {
    monad_t *runtime;
    monad_object_space_t *space;
    GlemaxMonadI64Procedure *i64_procedures;
} GlemaxMonadHost;

int glemax_monad_open(GlemaxMonadHost *host, monad_error_t *error);
int glemax_monad_close(GlemaxMonadHost *host, monad_error_t *error);
monad_object_space_t *glemax_monad_space(GlemaxMonadHost *host);
int glemax_monad_load_string(
    GlemaxMonadHost *host, const char *source_name, const char *source,
    monad_source_result_t **result, monad_error_t *error);
int glemax_monad_load_file(
    GlemaxMonadHost *host, const char *path,
    monad_source_result_t **result, monad_error_t *error);
int glemax_monad_find_i64(
    GlemaxMonadHost *host, const char *name,
    monad_i64_function_t *function, monad_error_t *error);
monad_value_t *glemax_monad_i64_procedure(
    GlemaxMonadHost *host, const char *name, monad_error_t *error);
int glemax_monad_define_i64_procedure(
    GlemaxMonadHost *host, const char *source_name, const char *binding_name,
    const char *docstring,
    monad_error_t *error);

#endif
