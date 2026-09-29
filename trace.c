#include "trace.h"

#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

bool trace_enabled = false;

static const char *const trace_names[TRACE__COUNT] = {
#define TRACE_NAME(id, name) name,
    TRACE_LIST(TRACE_NAME)
#undef TRACE_NAME
};

static uint64_t trace_total[TRACE__COUNT];  // inclusive
static uint64_t trace_self[TRACE__COUNT];   // exclusive of nested scopes
static uint64_t trace_calls[TRACE__COUNT];
static uint64_t trace_frames = 0;

// Window trees make draw_window() recursive, so the stack has to be deeper
// than a typical call chain. Overflow is handled by refusing to push, which
// leaves that scope unmeasured instead of corrupting the nesting.
#define TRACE_MAX_DEPTH 128

typedef struct {
    TraceSlot slot;
    uint64_t  start;
    uint64_t  child_ns;
} TraceFrame;

static TraceFrame trace_stack[TRACE_MAX_DEPTH];
static int trace_depth = 0;

static FILE *trace_out = NULL;
static bool  trace_reported = false;

bool trace_push(TraceSlot slot) {
    if (trace_depth >= TRACE_MAX_DEPTH) return false;
    TraceFrame *f = &trace_stack[trace_depth++];
    f->slot = slot;
    f->start = trace_now();
    f->child_ns = 0;
    return true;
}

// Accounts for one scope exit. The top of the stack is always this scope,
// because the macro pushes and pops in matching order.
void trace_scope_exit(TraceScope *ts) {
    if (!ts->active || trace_depth <= 0) return;

    TraceFrame *f = &trace_stack[trace_depth - 1];
    uint64_t now = trace_now();
    uint64_t elapsed = now > f->start ? now - f->start : 0;
    uint64_t self = elapsed > f->child_ns ? elapsed - f->child_ns : 0;

    trace_total[f->slot] += elapsed;
    trace_self[f->slot] += self;
    trace_calls[f->slot]++;

    trace_depth--;
    // Charge this scope's inclusive time to the parent, so the parent's self
    // time excludes it.
    if (trace_depth > 0) trace_stack[trace_depth - 1].child_ns += elapsed;
}

void trace_frame_done(void) { trace_frames++; }

static int cmp_desc(const void *a, const void *b) {
    uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
    return (x < y) - (x > y);
}

void trace_report(void) {
    if (!trace_enabled || trace_reported) return;
    trace_reported = true;

    FILE *out = trace_out ? trace_out : stderr;
    uint64_t frames = trace_frames ? trace_frames : 1;

    uint64_t total_self = 0;
    for (int i = 0; i < TRACE__COUNT; i++) total_self += trace_self[i];

    fprintf(out, "\n=== glemax trace ===\n");
    fprintf(out, "frames: %llu   (clock_gettime MONOTONIC)\n",
            (unsigned long long)trace_frames);
    if (trace_depth != 0)
        fprintf(out, "WARNING: %d scopes still open at exit\n", trace_depth);

    fprintf(out, "\n-- self time (exclusive; this is what to optimize) --\n");
    fprintf(out, "%-24s %13s %7s %11s %10s %11s %9s\n",
            "scope", "self_ms", "pct", "self_us/frm", "calls", "us/call", "calls/frm");

    // Sort a snapshot of indices by self time so the report is ordered.
    int order[TRACE__COUNT];
    for (int i = 0; i < TRACE__COUNT; i++) order[i] = i;
    for (int i = 1; i < TRACE__COUNT; i++) {          // insertion sort, n is tiny
        int key = order[i], j = i - 1;
        while (j >= 0 && trace_self[order[j]] < trace_self[key]) {
            order[j + 1] = order[j]; j--;
        }
        order[j + 1] = key;
    }
    (void)cmp_desc;

    for (int k = 0; k < TRACE__COUNT; k++) {
        int i = order[k];
        if (trace_calls[i] == 0) continue;
        double ms = (double)trace_self[i] / 1e6;
        double pct = total_self ? 100.0 * (double)trace_self[i] / (double)total_self : 0.0;
        double us_frame = (double)trace_self[i] / 1000.0 / (double)frames;
        double us_call = (double)trace_self[i] / (double)trace_calls[i] / 1000.0;
        double calls_frame = (double)trace_calls[i] / (double)frames;
        fprintf(out, "%-24s %13.3f %6.2f%% %11.2f %10llu %11.3f %9.2f\n",
                trace_names[i], ms, pct, us_frame,
                (unsigned long long)trace_calls[i], us_call, calls_frame);
    }

    fprintf(out, "\n-- inclusive time --\n");
    fprintf(out, "%-24s %13s %11s %10s\n", "scope", "total_ms", "us/frm", "calls");
    for (int i = 0; i < TRACE__COUNT; i++) {
        if (trace_calls[i] == 0) continue;
        fprintf(out, "%-24s %13.3f %11.2f %10llu\n",
                trace_names[i], (double)trace_total[i] / 1e6,
                (double)trace_total[i] / 1000.0 / (double)frames,
                (unsigned long long)trace_calls[i]);
    }

    if (out != stderr) fclose(out);
    fflush(stderr);
}

// Profiling runs are normally killed by `timeout`, so report on the signal
// instead of losing everything.
static void trace_signal_handler(int sig) {
    trace_report();
    _exit(sig == SIGINT ? 130 : 143);
}

void trace_init(void) {
    const char *env = getenv("GLEMAX_TRACE");
    if (!env || !*env || !strcmp(env, "0")) return;
    trace_enabled = true;

    const char *path = getenv("GLEMAX_TRACE_FILE");
    if (path && *path) {
        trace_out = fopen(path, "w");
        if (!trace_out)
            fprintf(stderr, "trace: cannot open %s, using stderr\n", path);
    }

    struct sigaction sa = { 0 };
    sa.sa_handler = trace_signal_handler;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGINT, &sa, NULL);
    sigaction(SIGTERM, &sa, NULL);
}
