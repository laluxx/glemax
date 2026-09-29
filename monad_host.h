#ifndef GLEMAX_MONAD_HOST_H
#define GLEMAX_MONAD_HOST_H

#include <stdint.h>

#include <monad/monad.h>

typedef struct GlemaxMonadHost {
    monad_t *runtime;
} GlemaxMonadHost;

int glemax_monad_open(GlemaxMonadHost *host, monad_error_t *error);
int glemax_monad_close(GlemaxMonadHost *host, monad_error_t *error);
int glemax_monad_load_string(
    GlemaxMonadHost *host, const char *source_name, const char *source,
    monad_source_result_t **result, monad_error_t *error);
int glemax_monad_load_file(
    GlemaxMonadHost *host, const char *path,
    monad_source_result_t **result, monad_error_t *error);
int glemax_monad_find_i64(
    GlemaxMonadHost *host, const char *name,
    monad_i64_function_t *function, monad_error_t *error);

#endif
