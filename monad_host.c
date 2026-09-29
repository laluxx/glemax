#include "monad_host.h"

#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The current compiler-generated source calls the live safe-point hook. A
 * graphical host owns its event loop, so the real integration will replace
 * this weak no-op with a render-thread-safe checkpoint implementation. */
__attribute__((weak)) void __monad_live_checkpoint(void) {}

int glemax_monad_open(GlemaxMonadHost *host, monad_error_t *error) {
    if (!host) {
        if (error) {
            error->status = MONAD_ERROR_INVALID_ARGUMENT;
            error->message = "Monad host is required";
        }
        return 0;
    }
    host->runtime = NULL;
    return monad_open(&host->runtime, error) == MONAD_OK;
}

int glemax_monad_close(GlemaxMonadHost *host, monad_error_t *error) {
    if (!host || !host->runtime) return 1;
    monad_status_t status = monad_close(host->runtime, error);
    if (status == MONAD_OK) host->runtime = NULL;
    return status == MONAD_OK;
}

int glemax_monad_load_string(
    GlemaxMonadHost *host, const char *source_name, const char *source,
    monad_source_result_t **result, monad_error_t *error) {
    if (!host || !host->runtime)
        return error ? (error->status = MONAD_ERROR_INVALID_ARGUMENT,
                        error->message = "Monad runtime is not open", 0) : 0;
    return monad_load_string(
        host->runtime, source_name, source, result, error) == MONAD_OK;
}

int glemax_monad_load_file(
    GlemaxMonadHost *host, const char *path,
    monad_source_result_t **result, monad_error_t *error) {
    if (!host || !host->runtime)
        return error ? (error->status = MONAD_ERROR_INVALID_ARGUMENT,
                        error->message = "Monad runtime is not open", 0) : 0;
    FILE *file = fopen(path, "rb");
    if (!file) {
        if (error) {
            error->status = MONAD_ERROR_IO;
            error->message = "could not open Monad source file";
        }
        return 0;
    }
    if (fseek(file, 0, SEEK_END) != 0) {
        fclose(file);
        if (error) {
            error->status = MONAD_ERROR_IO;
            error->message = "could not seek Monad source file";
        }
        return 0;
    }
    long size = ftell(file);
    if (size < 0 || fseek(file, 0, SEEK_SET) != 0) {
        fclose(file);
        if (error) {
            error->status = MONAD_ERROR_IO;
            error->message = "could not size Monad source file";
        }
        return 0;
    }
    char *source = malloc((size_t)size + 1);
    if (!source) {
        fclose(file);
        if (error) {
            error->status = MONAD_ERROR_OUT_OF_MEMORY;
            error->message = "could not allocate Monad source buffer";
        }
        return 0;
    }
    size_t read_count = fread(source, 1, (size_t)size, file);
    int close_status = fclose(file);
    if (read_count != (size_t)size || close_status != 0) {
        free(source);
        if (error) {
            error->status = MONAD_ERROR_IO;
            error->message = "could not read Monad source file";
        }
        return 0;
    }
    source[size] = '\0';
    monad_status_t status = monad_load_string(
        host->runtime, path, source, result, error);
    free(source);
    return status == MONAD_OK;
}

int glemax_monad_find_i64(
    GlemaxMonadHost *host, const char *name,
    monad_i64_function_t *function, monad_error_t *error) {
    if (!host || !host->runtime)
        return error ? (error->status = MONAD_ERROR_INVALID_ARGUMENT,
                        error->message = "Monad runtime is not open", 0) : 0;
    return monad_find_i64_function(
        host->runtime, name, function, error) == MONAD_OK;
}
