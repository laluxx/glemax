#include "render_scheduler.h"
#include <assert.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

int main(void) {
    unsetenv("GLEMAX_MAX_FPS");
    unsetenv("GLEMAX_BENCH_SECONDS");
    RenderScheduler s;
    render_scheduler_init(&s);
    assert(s.frame_interval == 0.0);
    assert(render_scheduler_frame_due(&s, 1.0));
    render_scheduler_note_frame(&s, 1.0);
    assert(render_scheduler_frame_due(&s, 1.000001));
    assert(render_scheduler_wait_seconds(&s, 1.0) == 0.0);
    assert(s.benchmark_duration == 0.0);

    setenv("GLEMAX_MAX_FPS", "144", 1);
    render_scheduler_init(&s);
    assert(fabs(s.frame_interval - 1.0 / 144.0) < 1e-9);
    render_scheduler_note_frame(&s, 10.0);
    assert(!render_scheduler_frame_due(&s, 10.001));
    assert(render_scheduler_frame_due(&s, 10.008));
    assert(render_scheduler_wait_seconds(&s, 10.001) > 0.0);

    setenv("GLEMAX_BENCH_SECONDS", "2", 1);
    render_scheduler_init(&s);
    assert(fabs(s.benchmark_duration - 2.0) < 1e-9);
    assert(!render_scheduler_benchmark_done(&s, s.started_at + 1.999));
    assert(render_scheduler_benchmark_done(&s, s.started_at + 2.0));

    setenv("GLEMAX_BENCH_SECONDS", "invalid", 1);
    render_scheduler_init(&s);
    assert(s.benchmark_duration == 0.0);

    puts("ok: render scheduler is uncapped by default and explicit when capped");
    return 0;
}
