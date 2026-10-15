#define _POSIX_C_SOURCE 200809L
#include "adapter.h"
#include <time.h>
#include <errno.h>

#define BINDINGS 8192
#define LIST_SIZE 256
static char names[BINDINGS][32];
/* Globals are GC roots for the Guile worker. */
static Obj table, sequence, proc, argument, patterns[3];
static ScalarCell cached;
static const char *cases[] = {"binding-find", "cached-read", "cached-write",
    "call-retained", "call-named", "symbol-intern", "list-build-release",
    "list-walk", "string-create-release", "completion-try",
    "completion-all", "completion-exact", "language-call", "language-nullary"};

static uint64_t operation(int which, size_t i) {
    Obj o;
    size_t n;
    switch (which) {
    case 0: o = read_cell(find(names[(i * 4051) & (BINDINGS - 1)])); n = integer(o); drop(o); return n;
    case 1: return (uint64_t)read_i64_cell(cached);
    case 2: write_i64_cell(cached, (int64_t)(i & 1)); return i & 1;
    case 3: o = call(proc, argument); n = integer(o); drop(o); return n;
    case 4: o = call_named(argument); n = integer(o); drop(o); return n;
    case 5: o = symbol(names[(i * 4051) & (BINDINGS - 1)]); drop(o); return 13;
    case 6:
        o = nil();
        for (n = 0; n < LIST_SIZE; n++) {
            Obj cell = pair(argument, o); drop(o); o = cell;
        }
        drop(o); return LIST_SIZE;
    case 7:
        n = 0;
        o = sequence;
        for (;;) {
            int64_t head;
            Obj tail;
            if (!list_i64_step(o, &head, &tail)) break;
            n += (size_t)head;
            o = tail;
        }
        return n;
    case 8:
        o = text("0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef");
        n = string_length(o); drop(o); return n;
    case 12: return language_call(i);
    case 13: return language_nullary_call();
    default: return completion(patterns[which - 9], table, which - 9);
    }
}

int main(int argc, char **argv) {
    if (argc != 3) return 2;
    char *end;
    errno = 0;
    unsigned long iterations = strtoul(argv[2], &end, 10);
    if (errno || *end || !iterations || iterations > 100000000) return 2;
    int which = -1;
    for (size_t i = 0; i < sizeof(cases)/sizeof(*cases); i++)
        if (!strcmp(argv[1], cases[i])) which = (int)i;
    if (which < 0) return 2;
    boot();
    table = nil(); sequence = nil();
    for (size_t i = 0; i < BINDINGS; i++) {
        snprintf(names[i], sizeof(names[i]), "command-%05zu", i);
        Obj value = number((int64_t)i); define(names[i], value); drop(value);
        Obj s = symbol(names[i]); drop(s); /* Intern hits, not insertion. */
    }
    for (size_t i = BINDINGS; i--;) {
        Obj s = text(names[i]), cell = pair(s, table);
        drop(s); drop(table); table = cell;
    }
    for (size_t i = LIST_SIZE; i--;) {
        Obj v = number((int64_t)i), cell = pair(v, sequence);
        drop(v); drop(sequence); sequence = cell;
    }
    argument = number(41);
    cached = define_i64_cell("bench-value", 41);
    proc = install_call();
    patterns[0] = text("command-");
    patterns[1] = text("command-000");
    patterns[2] = text("command-04096");
    if (which == 12 || which == 13) install_language();
    uint64_t checksum = 0;
    struct timespec begin, stop;
    if (clock_gettime(CLOCK_MONOTONIC, &begin)) return 1;
    for (size_t i = 0; i < iterations; i++) checksum += operation(which, i);
    if (clock_gettime(CLOCK_MONOTONIC, &stop)) return 1;
    uint64_t elapsed = (uint64_t)(stop.tv_sec - begin.tv_sec) * 1000000000 +
                       stop.tv_nsec - begin.tv_nsec;
    printf("{\"elapsed_ns\":%llu,\"checksum\":%llu,\"iterations\":%lu}\n",
           (unsigned long long)elapsed, (unsigned long long)checksum, iterations);
    drop(table); drop(sequence); drop(proc); drop(argument);
    release_i64_cell(cached);
    for (size_t i = 0; i < 3; i++) drop(patterns[i]);
    if (which == 12 || which == 13) finish_language();
    finish();
    return 0;
}
