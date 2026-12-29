#include "monad_image.h"

#include <assert.h>
#include <string.h>
#include <stdlib.h>

extern const char *test_last_runtime_callback_error;

/* What the image uses from files that are not linked here. */
void profiler_keep_call_stack(bool keep) { (void)keep; }
void lisp_wrong_type_arg(const char *subr, int argno, Lisp value) {
    (void)value;
    lisp_errorf(subr, "Wrong type argument %d", argno);
}

static unsigned bridge_reentry_calls;

static Lisp bridge_reenter(Lisp procedure) {
    ++bridge_reentry_calls;
    return lisp_call_0(procedure);
}

static int native_query_calls;
static int64_t native_query(void) {
    ++native_query_calls;
    return 42;
}

int main(void) {
    lisp_core_boot(true);
    GlemaxMonadImage *image = lisp_monad_image();
    assert(image);

    /* A closed scalar query is a real nullary C ABI import. Repeated
     * compiled calls must bypass the universal primitive adapter entirely. */
    assert(glemax_monad_image_publish_i64_query(image, "native-query", native_query));
    assert(glemax_monad_image_eval_quiet(image,
        "(define (sum-native-queries [count : Int] -> Int) "
        "(if (= count 0) 0 (+ (native-query) (sum-native-queries (- count 1)))))"));
    glemax_monad_image_reset_primitive_call_count(image);
    assert(glemax_monad_image_eval_quiet(image,
        "(define native-query-total (sum-native-queries 100))"));
    assert(native_query_calls == 100);
    assert(glemax_monad_image_primitive_call_count(image) == 0);
    Lisp native_total = NULL;
    assert(glemax_monad_image_binding_value(image, "native-query-total", &native_total));
    assert(lisp_c_int(native_total) == 4200);
    lisp_drop(&native_total);

    /* Cold reflection must expose a callable adapter with the real ABI, not
     * reinterpret a raw i64 result as RuntimeValue*. The direct import above
     * must remain raw even though this separate dynamic use returns a box. */
    Lisp reflected_query = NULL;
    assert(glemax_monad_image_binding_value(image, "native-query", &reflected_query));
    assert(lisp_is_procedure(reflected_query));
    Lisp reflected_result = lisp_call(reflected_query, 0, NULL);
    assert(lisp_is_integer(reflected_result) && lisp_c_int(reflected_result) == 42);
    lisp_drop(&reflected_result);
    lisp_drop(&reflected_query);

    assert(glemax_monad_image_eval(
        image, "(define (image-add x y) (+ x y))"));
    assert(glemax_monad_image_eval(
        image, "(define image-documentation 42 \"Monad-owned docs\")"));
    assert(glemax_monad_image_documentation(image, "image-documentation"));
    assert(strcmp(glemax_monad_image_documentation(
        image, "image-documentation"), "Monad-owned docs") == 0);
    assert(glemax_monad_image_eval(image, "(image-add 20 22)"));
    assert(glemax_monad_image_eval(
        image, "(define (image-zero-arg) 42)"));
    Lisp image_procedure = LISP_NIL;
    assert(glemax_monad_image_binding_value(
        image, "image-zero-arg", &image_procedure));
    assert(lisp_is_procedure(image_procedure));
    Lisp image_result = lisp_call(image_procedure, 0, NULL);
    assert(lisp_is_integer(image_result));
    assert(lisp_to_int(image_result) == 42);
    lisp_drop(&image_result);
    lisp_drop(&image_procedure);

    /* A missing image binding must be negatively cached: C-side modeline and
     * compatibility lookups should not enumerate the whole live image on
     * every frame just to rediscover absence. */
    glemax_monad_image_reset_binding_enumeration_count();
    bool found = false;
    Lisp missing = lisp_lookup("image-missing-for-cache", &found);
    assert(!found);
    lisp_drop(&missing);
    missing = lisp_lookup("image-missing-for-cache", &found);
    assert(!found);
    lisp_drop(&missing);
    assert(glemax_monad_image_binding_enumeration_count() <= 1);

    /* A successful cache entry is also a snapshot: image re-evaluation must
     * invalidate it before C observes the redefined value. */
    assert(lisp_monad_eval("(define image-cache-value 1)"));
    Lisp cached = lisp_lookup("image-cache-value", &found);
    assert(found && lisp_is_integer(cached) && lisp_to_int(cached) == 1);
    lisp_drop(&cached);
    assert(lisp_monad_eval("(set! image-cache-value 2)"));
    cached = lisp_lookup("image-cache-value", &found);
    assert(found && lisp_is_integer(cached) && lisp_to_int(cached) == 2);
    lisp_drop(&cached);

    assert(glemax_monad_image_load_file(
        image, "tests/fixtures/monad-image.mon"));
    assert(glemax_monad_image_eval(image, "(image-file-add 20 22)"));
    assert(!glemax_monad_image_load_file(
        image, "tests/fixtures/diagnostic-missing.mon"));

    /* A RuntimeValue closure passed through a published host primitive can
     * re-enter this bridge. Stop a malformed callback cycle before it
     * exhausts the editor thread's C stack, and preserve a readable report. */
    lisp_c_define_gsubr("test-bridge-reenter", 1, 0, 0,
                        (void *)(uintptr_t)bridge_reenter);
    assert(lisp_monad_eval(
        "(define (test-bridge-loop) (test-bridge-reenter test-bridge-loop))"));
    Lisp bridge_loop = NULL;
    assert(glemax_monad_image_binding_value(
        image, "test-bridge-loop", &bridge_loop));
    Lisp bridge_result = LISP_NIL;
    char *bridge_error = lisp_call_protected(bridge_loop, 0, NULL,
                                             &bridge_result);
    assert(!bridge_error);
    assert(lisp_nil_p(bridge_result));
    assert(bridge_reentry_calls > 0 && bridge_reentry_calls <= 32);
    assert(test_last_runtime_callback_error &&
           strstr(test_last_runtime_callback_error, "callback recursion"));
    unsigned calls_at_quarantine = bridge_reentry_calls;
    lisp_drop(&bridge_result);
    bridge_result = LISP_NIL;
    bridge_error = lisp_call_protected(bridge_loop, 0, NULL, &bridge_result);
    assert(!bridge_error && lisp_nil_p(bridge_result));
    assert(bridge_reentry_calls <= calls_at_quarantine + 1);
    unsigned calls_after_first_retry = bridge_reentry_calls;
    lisp_drop(&bridge_result);
    bridge_result = LISP_NIL;
    bridge_error = lisp_call_protected(bridge_loop, 0, NULL, &bridge_result);
    assert(!bridge_error && lisp_nil_p(bridge_result));
    assert(bridge_reentry_calls <= calls_after_first_retry + 1);
    lisp_drop(&bridge_result);
    lisp_drop(&bridge_loop);

    /* Compiled language errors must unwind to their compiler-owned callback
     * guard, leaving the host bridge depth and persistent evaluator intact. */
    assert(glemax_monad_image_eval_quiet(image,
        "(define (compiled-error-command) (error \"λ Ω →\"))"));
    Lisp compiled_error = NULL;
    assert(glemax_monad_image_binding_value(image, "compiled-error-command",
                                            &compiled_error));
    for (int attempt = 0; attempt < 40; attempt++) {
        Lisp failed_result = NULL;
        char *diagnostic = lisp_call_protected(compiled_error, 0, NULL,
                                             &failed_result);
        assert(diagnostic && strstr(diagnostic, "λ Ω →"));
        free(diagnostic);
        lisp_drop(&failed_result);
    }
    lisp_drop(&compiled_error);
    assert(glemax_monad_image_eval_quiet(image,
        "(define after-compiled-error 42)"));
    Lisp after_error = NULL;
    assert(glemax_monad_image_binding_value(image, "after-compiled-error", &after_error));
    assert(lisp_to_int(after_error) == 42);
    lisp_drop(&after_error);

    assert(!glemax_monad_image_load_file(image, "tests/fixtures/backtrace-syntax.mon"));
    const monad_compiler_diagnostic_t *syntax = glemax_monad_image_diagnostic(image);
    assert(syntax && syntax->phase == MONAD_COMPILER_PHASE_PARSE);
    assert(syntax->line && syntax->column);
    assert(!strcmp(syntax->source_name, "tests/fixtures/backtrace-syntax.mon"));
    assert(syntax->message && *syntax->message);

    lisp_core_shutdown();
    return 0;
}
