#include "../monad_host.h"

#include <assert.h>
#include <stdio.h>

int main(void) {
    GlemaxMonadHost host = {0};
    monad_error_t error = {0};
    monad_source_result_t *result = NULL;
    monad_i64_function_t increment = NULL;

    assert(glemax_monad_open(&host, &error));
    assert(glemax_monad_load_string(
        &host, "memory://glemax-monad-host.mon",
        "define increment :: Int -> Int\n"
        "  value -> value + 1\n",
        &result, &error));
    assert(result && monad_source_result_is_valid(result));
    assert(monad_source_result_is_published(result));
    monad_source_result_destroy(result);

    assert(glemax_monad_find_i64(&host, "increment", &increment, &error));
    assert(increment(41) == 42);
    assert(glemax_monad_close(&host, &error));

    puts("glemax Monad host passed");
    return 0;
}
