#include "render_scheduler.h"

#include <errno.h>
#include <stdlib.h>
#include <time.h>

static double positive_env_double(const char *name, double fallback) {
    const char *value = getenv(name);
    if (!value || !*value) return fallback;
    errno = 0;
    char *end = NULL;
    double parsed = strtod(value, &end);
    if (errno || end == value || *end != '\0' || parsed <= 0.0) return fallback;
    return parsed;
}

double render_scheduler_now(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec + (double)ts.tv_nsec / 1000000000.0;
}

void render_scheduler_init(RenderScheduler *scheduler) {
    if (!scheduler) return;
    const double max_fps = positive_env_double("GLEMAX_MAX_FPS", 0.0);
    scheduler->frame_interval = max_fps > 0.0 ? 1.0 / max_fps : 0.0;
    scheduler->next_frame_deadline = -1.0;
    scheduler->timer_interval = 1.0 / positive_env_double("GLEMAX_TIMER_HZ", 100.0);
    scheduler->next_timer_deadline = -1.0;
    scheduler->started_at = render_scheduler_now();
    scheduler->benchmark_duration = positive_env_double("GLEMAX_BENCH_SECONDS", 0.0);
}

bool render_scheduler_frame_due(const RenderScheduler *scheduler, double now) {
    return !scheduler || scheduler->frame_interval <= 0.0 ||
           scheduler->next_frame_deadline < 0.0 || now >= scheduler->next_frame_deadline;
}

void render_scheduler_note_frame(RenderScheduler *scheduler, double now) {
    if (!scheduler) return;
    scheduler->next_frame_deadline = scheduler->frame_interval > 0.0
        ? now + scheduler->frame_interval : now;
}

bool render_scheduler_timer_due(const RenderScheduler *scheduler, double now) {
    return !scheduler || scheduler->next_timer_deadline < 0.0 ||
           now >= scheduler->next_timer_deadline;
}

void render_scheduler_note_timer(RenderScheduler *scheduler, double now) {
    if (!scheduler) return;
    scheduler->next_timer_deadline = now + scheduler->timer_interval;
}

double render_scheduler_wait_seconds(const RenderScheduler *scheduler, double now) {
    if (!scheduler || scheduler->frame_interval <= 0.0)
        return 0.0; /* maximum-throughput mode: never sleep between frames */

    double wait = scheduler->next_frame_deadline - now;
    double timer_wait = scheduler->next_timer_deadline - now;
    if (scheduler->next_timer_deadline >= 0.0 && timer_wait < wait) wait = timer_wait;
    return wait > 0.0 ? wait : 0.0;
}

bool render_scheduler_benchmark_done(const RenderScheduler *scheduler, double now) {
    return scheduler && scheduler->benchmark_duration > 0.0 &&
           now - scheduler->started_at >= scheduler->benchmark_duration;
}
