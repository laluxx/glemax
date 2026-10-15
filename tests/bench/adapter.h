#pragma once
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>

#ifdef BENCH_GUILE
#include <libguile.h>
typedef SCM Obj;
typedef SCM Cell;
typedef SCM *ScalarCell;
static SCM cached_variable;
static void boot(void) { scm_init_guile(); }
static void finish(void) { scm_gc(); }
static Obj number(int64_t n) { return scm_from_int64(n); }
static int64_t integer(Obj o) { return scm_to_int64(o); }
static Obj text(const char *s) { return scm_from_utf8_string(s); }
static Obj symbol(const char *s) { return scm_from_utf8_symbol(s); }
static Obj nil(void) { return SCM_EOL; }
static void drop(Obj o) { (void)o; }
static Obj pair(Obj a, Obj b) { return scm_cons(a, b); }
static int is_pair(Obj o) { return scm_is_pair(o); }
static Obj car(Obj o) { return scm_car(o); }
static Obj cdr(Obj o) { return scm_cdr(o); }
static int list_i64_step(Obj o, int64_t *head, Obj *tail) {
    if (!scm_is_pair(o)) return 0;
    *head = scm_to_int64(scm_car(o));
    *tail = scm_cdr(o);
    return 1;
}
static Cell define(const char *s, Obj o) { return scm_c_define(s, o); }
static ScalarCell define_i64_cell(const char *s, int64_t n) {
    cached_variable = scm_c_define(s, scm_from_int64(n));
    return &cached_variable;
}
static Cell find(const char *s) { return scm_c_lookup(s); }
static Obj read_cell(Cell c) { return scm_variable_ref(c); }
static int64_t read_i64_cell(ScalarCell c) { return scm_to_int64(SCM_VARIABLE_REF(*c)); }
static void write_i64_cell(ScalarCell c, int64_t n) { SCM_VARIABLE_SET(*c, scm_from_int64(n)); }
static void release_i64_cell(ScalarCell c) { (void)c; }
static Obj add_one(Obj o) { return number(integer(o) + 1); }
static Obj install_call(void) { return scm_c_define_gsubr("bench-add", 1, 0, 0, add_one); }
static Obj call(Obj proc, Obj arg) { return scm_call_1(proc, arg); }
static Obj call_named(Obj arg) { return call(read_cell(find("bench-add")), arg); }
static Obj language_proc;
static Obj language_nullary_proc;
static void install_language(void) {
    scm_c_eval_string("(use-modules (system base compile))");
    language_proc = scm_c_eval_string("(compile '(lambda (x) x))");
    language_nullary_proc = scm_c_eval_string("(compile '(lambda () 41))");
}
static uint64_t language_call(size_t i) {
    return (uint64_t)scm_to_int64(scm_call_1(language_proc, scm_from_size_t(i & 255)));
}
static uint64_t language_nullary_call(void) {
    return (uint64_t)scm_to_int64(scm_call_0(language_nullary_proc));
}
static void finish_language(void) {
    scm_remember_upto_here_2(language_proc, language_nullary_proc);
}
static size_t string_length(Obj o) { return scm_c_string_length(o); }
static size_t completion(Obj pattern, Obj table, int action) {
    /* Guile has no Emacs completion primitive. This is the C host adapter
     * used by Glemax's Guile-era path: copy each candidate, scan, reverse. */
    char *prefix = scm_to_utf8_string(pattern);
    size_t pn = strlen(prefix), count = 0, bestn = 0;
    char *best = NULL;
    Obj matches = SCM_EOL;
    for (Obj p = table; is_pair(p); p = cdr(p)) {
        Obj item = car(p);
        char *s = scm_to_utf8_string(item);
        if (!strncmp(s, prefix, pn) && (action != 2 || strlen(s) == pn)) {
            count++;
            if (action == 1) matches = pair(item, matches);
            else if (!best) { best = strdup(s); bestn = strlen(s); }
            else {
                size_t n = 0;
                while (n < bestn && s[n] && best[n] == s[n]) n++;
                bestn = n;
            }
        }
        free(s);
    }
    if (action == 1) { matches = scm_reverse(matches); count = scm_to_size_t(scm_length(matches)); }
    size_t result = action == 0 ? bestn : action == 1 ? count : count != 0;
    free(prefix);
    free(best);
    scm_remember_upto_here_2(table, matches);
    return result;
}
#else
#include "completion.h"
#include "monad_host.h"
typedef monad_value_t *Obj;
typedef monad_dynamic_binding_t *Cell;
typedef monad_dynamic_i64_ref_t *ScalarCell;
static monad_runtime_t *runtime;
static monad_thread_t *thread;
static monad_object_space_t *space;
static monad_error_t error;
static monad_dynamic_i64_ref_t cached_scalar_ref;
static void checked(monad_status_t s) {
    if (s != MONAD_OK) { fprintf(stderr, "%s\n", error.message); exit(1); }
}
static void boot(void) {
    monad_runtime_config_t cfg;
    monad_runtime_config_init(&cfg);
    checked(monad_runtime_create(&cfg, &runtime, &error));
    checked(monad_thread_attach(runtime, &thread, &error));
    checked(monad_object_space_create(thread, &space, &error));
}
static void finish(void) {
    checked(monad_object_space_destroy(space, &error));
    checked(monad_thread_detach(thread, &error));
    checked(monad_runtime_destroy(runtime, &error));
}
static Obj number(int64_t n) { Obj o; checked(monad_value_make_i64(space, n, &o, &error)); return o; }
static int64_t integer(Obj o) {
    int64_t n;
    if (monad_value_i64_immediate_unbox(o, &n)) return n;
    checked(monad_value_as_i64(o, &n, &error));
    return n;
}
static Obj text(const char *s) { Obj o; checked(monad_value_make_string(space, s, strlen(s), &o, &error)); return o; }
static Obj symbol(const char *s) { Obj o; checked(monad_value_intern_symbol(space, s, &o, &error)); return o; }
static Obj nil(void) { return monad_value_nil(space); }
static void drop(Obj o) { monad_value_release(o); }
static Obj pair(Obj a, Obj b) { Obj o; checked(monad_value_cons(space, a, b, &o, &error)); return o; }
static int is_pair(Obj o) { return monad_value_kind(o) == MONAD_VALUE_CONS; }
static Obj cdr(Obj o) { return (Obj)monad_value_cdr_borrowed(o); }
static int list_i64_step(Obj o, int64_t *head, Obj *tail) {
    monad_i64_pair_step_t step = monad_value_i64_pair_step_borrowed(o);
    if (!step.cdr) return 0;
    *head = step.car;
    *tail = (Obj)step.cdr;
    return 1;
}
static Cell define(const char *s, Obj o) { Cell c; checked(monad_dynamic_define(space, s, o, NULL, &c, &error)); return c; }
static ScalarCell define_i64_cell(const char *s, int64_t n) {
    monad_value_t *value = monad_value_i64_immediate(n);
    if (!value) checked(monad_value_make_i64(space, n, &value, &error));
    monad_dynamic_binding_t *binding = NULL;
    checked(monad_dynamic_define(space, s, value, NULL, &binding, &error));
    if (!monad_value_is_immediate_i64(value)) monad_value_release(value);
    checked(monad_dynamic_binding_borrow_i64(binding, &cached_scalar_ref, &error));
    return &cached_scalar_ref;
}
static Cell find(const char *s) { Cell c; checked(monad_dynamic_find(space, s, &c, &error)); return c; }
static Obj read_cell(Cell c) { Obj o; checked(monad_dynamic_binding_get(c, &o, &error)); return o; }
static int64_t read_i64_cell(ScalarCell c) {
    int64_t n;
    if (!monad_dynamic_i64_ref_read(c, &n)) {
        fputs("stale Monad scalar-cell reference\n", stderr);
        exit(EXIT_FAILURE);
    }
    return n;
}
static void write_i64_cell(ScalarCell c, int64_t n) {
    if (!monad_dynamic_i64_ref_write(c, n)) {
        fputs("stale Monad scalar-cell reference\n", stderr);
        exit(EXIT_FAILURE);
    }
}
static void release_i64_cell(ScalarCell c) {
    (void)c;
}
static monad_status_t add_one(monad_object_space_t *s, size_t argc,
    Obj const *argv, Obj *result, void *ctx, monad_error_t *e) {
    (void)argc; (void)ctx;
    int64_t n;
    monad_status_t status = monad_value_as_i64(argv[0], &n, e);
    return status == MONAD_OK ? monad_value_make_i64(s, n + 1, result, e) : status;
}
static Obj install_call(void) {
    monad_dynamic_procedure_descriptor_t d;
    monad_dynamic_procedure_descriptor_init(&d);
    d.name = "bench-add"; d.minimum_arity = 1; d.maximum_arity = 1; d.function = add_one;
    Cell c;
    checked(monad_dynamic_define_procedure(space, &d, &c, &error));
    Obj o; checked(monad_dynamic_binding_get_function(c, &o, &error)); return o;
}
static Obj call(Obj proc, Obj arg) { Obj o; checked(monad_value_call(space, proc, 1, &arg, &o, &error)); return o; }
static Obj call_named(Obj arg) { Obj o; checked(monad_dynamic_call_named(space, "bench-add", 1, &arg, &o, &error)); return o; }
static GlemaxMonadHost language_host;
static monad_i64_function_t language_proc;
typedef int64_t (*monad_nullary_i64_function_t)(void);
static monad_nullary_i64_function_t language_nullary_proc;
static monad_read_t *language_nullary_read;
static void install_language(void) {
    if (!glemax_monad_open(&language_host, &error)) { fprintf(stderr, "%s\n", error.message); exit(1); }
    monad_source_result_t *result = NULL;
    if (!glemax_monad_load_string(&language_host, "memory://bench.mon",
        "(module Main)\n"
        "(define (bench-language [x : Int] -> Int) x)\n"
        "define bench-language-nullary :: Int\n  (lambda () 41)\n",
        &result, &error)) { fprintf(stderr, "%s\n", error.message); exit(1); }
    if (!monad_source_result_is_published(result)) {
        for (size_t i = 0; i < monad_source_result_diagnostic_count(result); i++)
            fprintf(stderr, "%s\n", monad_source_result_diagnostic_message(result, i));
        exit(1);
    }
    monad_source_result_destroy(result);
    if (!glemax_monad_find_i64(&language_host, "bench-language", &language_proc, &error)) {
        fprintf(stderr, "%s\n", error.message); exit(1);
    }
    monad_abi_signature_t signature;
    monad_abi_signature_init(&signature, MONAD_ABI_I64, NULL, 0);
    if (monad_read_begin_signature(language_host.runtime, &signature,
                                   &language_nullary_read, &error) != MONAD_OK) {
        fprintf(stderr, "%s\n", error.message); exit(1);
    }
    monad_native_address_t address = NULL;
    if (monad_read_find_native(language_nullary_read, "bench-language-nullary",
                               &address, &error) != MONAD_OK || !address) {
        fprintf(stderr, "%s\n", error.message); exit(1);
    }
    language_nullary_proc = (monad_nullary_i64_function_t)address;
}
static uint64_t language_call(size_t i) { return (uint64_t)language_proc((int64_t)(i & 255)); }
static uint64_t language_nullary_call(void) {
    return (uint64_t)language_nullary_proc();
}
static void finish_language(void) {
    if (language_nullary_read) {
        monad_read_end(language_nullary_read);
        language_nullary_read = NULL;
    }
    if (!glemax_monad_close(&language_host, &error)) { fprintf(stderr, "%s\n", error.message); exit(1); }
}
static size_t string_length(Obj o) { const char *s; size_t n; checked(monad_value_bytes(o, &s, &n, &error)); return n; }
static size_t completion(Obj pattern, Obj table, int action) {
    Obj result;
    checked(glemax_completion(space, (GlemaxCompletionAction)action, pattern,
                              table, NULL, false, &result, &error));
    size_t count = 0;
    if (!action) count = string_length(result);
    else if (action == 1) for (Obj p = result; is_pair(p); p = cdr(p)) count++;
    else count = monad_value_is_true(result);
    drop(result);
    return count;
}
#endif
