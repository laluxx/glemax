#pragma once

#include <stdbool.h>

typedef struct {
    double frame_interval;
    double next_frame_deadline;
    double timer_interval;
    double next_timer_deadline;
    double started_at;
    double benchmark_duration;
} RenderScheduler;

/* Default policy is deliberately uncapped.  Obsidian uses immediate present,
 * and silently imposing 60 Hz here turned a renderer regression into a hard
 * ceiling.  Users who want a cap can set GLEMAX_MAX_FPS (for example 144). */
void render_scheduler_init(RenderScheduler *scheduler);
double render_scheduler_now(void);
bool render_scheduler_frame_due(const RenderScheduler *scheduler, double now);
void render_scheduler_note_frame(RenderScheduler *scheduler, double now);
bool render_scheduler_timer_due(const RenderScheduler *scheduler, double now);
void render_scheduler_note_timer(RenderScheduler *scheduler, double now);
double render_scheduler_wait_seconds(const RenderScheduler *scheduler, double now);
bool render_scheduler_benchmark_done(const RenderScheduler *scheduler, double now);
