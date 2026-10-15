#include "monad_host.h"

#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The current compiler-generated source calls the live safe-point hook. A
 * graphical host owns its event loop, so the real integration will replace
 * this weak no-op with a render-thread-safe checkpoint implementation. */
__attribute__((weak)) void __monad_live_checkpoint(void) {}

struct GlemaxMonadI64Procedure {
    monad_i64_function_t function;
    GlemaxMonadI64Procedure *next;
};

static monad_status_t call_i64_procedure(
    monad_object_space_t *space, size_t argc, monad_value_t *const *argv,
    monad_value_t **result, void *context, monad_error_t *error) {
    GlemaxMonadI64Procedure *procedure = context;
    if (!procedure || argc != 1 || !argv || !result) {
        if (error) {
            error->status = MONAD_ERROR_INVALID_ARGUMENT;
            error->message = "invalid Int procedure call";
        }
        return MONAD_ERROR_INVALID_ARGUMENT;
    }
    int64_t argument = 0;
    monad_status_t status = monad_value_as_i64(argv[0], &argument, error);
    if (status != MONAD_OK) return status;
    return monad_value_make_i64(
        space, procedure->function(argument), result, error);
}

int glemax_monad_open(GlemaxMonadHost *host, monad_error_t *error) {
    if (!host) {
        if (error) {
            error->status = MONAD_ERROR_INVALID_ARGUMENT;
            error->message = "Monad host is required";
        }
        return 0;
    }
    host->runtime = NULL;
    host->space = NULL;
    host->i64_procedures = NULL;
    if (monad_open(&host->runtime, error) != MONAD_OK) return 0;
    monad_status_t status = monad_object_space_create(
        monad_thread_handle(host->runtime), &host->space, error);
    if (status != MONAD_OK) {
        monad_close(host->runtime, error);
        host->runtime = NULL;
        return 0;
    }
    return 1;
}

int glemax_monad_close(GlemaxMonadHost *host, monad_error_t *error) {
    if (!host || !host->runtime) return 1;
    if (host->space) {
        monad_status_t status = monad_object_space_destroy(host->space, error);
        if (status != MONAD_OK) return 0;
        host->space = NULL;
    }
    while (host->i64_procedures) {
        GlemaxMonadI64Procedure *procedure = host->i64_procedures;
        host->i64_procedures = procedure->next;
        free(procedure);
    }
    monad_status_t status = monad_close(host->runtime, error);
    if (status == MONAD_OK) host->runtime = NULL;
    return status == MONAD_OK;
}

monad_object_space_t *glemax_monad_space(GlemaxMonadHost *host) {
    return host ? host->space : NULL;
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

monad_value_t *glemax_monad_i64_procedure(
    GlemaxMonadHost *host, const char *name, monad_error_t *error) {
    if (!host || !host->runtime || !host->space || !name) {
        if (error) {
            error->status = MONAD_ERROR_INVALID_ARGUMENT;
            error->message = "Monad host, space, and function name are required";
        }
        return NULL;
    }
    monad_i64_function_t function = NULL;
    if (!glemax_monad_find_i64(host, name, &function, error)) return NULL;

    GlemaxMonadI64Procedure *context = calloc(1, sizeof(*context));
    if (!context) {
        if (error) {
            error->status = MONAD_ERROR_OUT_OF_MEMORY;
            error->message = "could not allocate Monad procedure context";
        }
        return NULL;
    }
    context->function = function;
    context->next = host->i64_procedures;
    host->i64_procedures = context;

    monad_dynamic_procedure_descriptor_t descriptor;
    monad_dynamic_procedure_descriptor_init(&descriptor);
    descriptor.name = name;
    descriptor.minimum_arity = 1;
    descriptor.maximum_arity = 1;
    descriptor.function = call_i64_procedure;
    descriptor.context = context;

    monad_value_t *procedure = NULL;
    monad_status_t status = monad_value_make_procedure(
        host->space, &descriptor, &procedure, error);
    if (status != MONAD_OK) {
        host->i64_procedures = context->next;
        free(context);
        return NULL;
    }
    return procedure;
}

int glemax_monad_define_i64_procedure(
    GlemaxMonadHost *host, const char *source_name, const char *binding_name,
    const char *docstring,
    monad_error_t *error) {
    if (!host || !host->runtime || !host->space || !source_name ||
        !binding_name) {
        if (error) {
            error->status = MONAD_ERROR_INVALID_ARGUMENT;
            error->message = "Monad host, space, and function name are required";
        }
        return 0;
    }
    monad_i64_function_t function = NULL;
    if (!glemax_monad_find_i64(host, source_name, &function, error)) return 0;

    GlemaxMonadI64Procedure *context = calloc(1, sizeof(*context));
    if (!context) {
        if (error) {
            error->status = MONAD_ERROR_OUT_OF_MEMORY;
            error->message = "could not allocate Monad procedure context";
        }
        return 0;
    }
    context->function = function;

    monad_dynamic_procedure_descriptor_t descriptor;
    monad_dynamic_procedure_descriptor_init(&descriptor);
    descriptor.name = binding_name;
    descriptor.docstring = docstring;
    descriptor.minimum_arity = 1;
    descriptor.maximum_arity = 1;
    descriptor.function = call_i64_procedure;
    descriptor.context = context;

    monad_dynamic_binding_t *binding = NULL;
    monad_status_t status = monad_dynamic_define_procedure(
        host->space, &descriptor, &binding, error);
    if (status != MONAD_OK) {
        free(context);
        return 0;
    }
    context->next = host->i64_procedures;
    host->i64_procedures = context;
    return 1;
}
