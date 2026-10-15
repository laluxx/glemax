#include "trace.h"
#ifndef GLEMAX_TRACE_NO_NATIVE_PROFILER
#include "profiler_native.h"
#endif

#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <unistd.h>

bool glemax_trace_enabled = false;

static const char *const trace_names[TRACE__COUNT] = {
#define TRACE_NAME(id, name) name,
    TRACE_LIST(TRACE_NAME)
#undef TRACE_NAME
};

static uint64_t trace_total[TRACE__COUNT]; // inclusive
static uint64_t trace_self[TRACE__COUNT];  // exclusive of nested scopes
static uint64_t trace_calls[TRACE__COUNT];
static uint64_t trace_frames = 0;
#define TRACE_FRAME_SAMPLE_CAP 65536
static uint64_t trace_frame_samples[TRACE_FRAME_SAMPLE_CAP];
static size_t trace_frame_sample_count = 0;
static uint64_t engine_frames;
static uint64_t engine_begin_fence_wait_ns;
static uint64_t engine_geometry_upload_ns;
static uint64_t engine_acquire_image_ns;
static uint64_t engine_image_fence_wait_ns;
static uint64_t engine_command_record_ns;
static uint64_t engine_queue_submit_ns;
static uint64_t engine_queue_present_ns;
static uint64_t engine_vertex2d_data_bytes;
static uint64_t engine_vertex2d_count;

// Window trees make draw_window() recursive, so the stack has to be deeper
// than a typical call chain. Overflow is handled by refusing to push, which
// leaves that scope unmeasured instead of corrupting the nesting.
#define TRACE_MAX_DEPTH 128

typedef struct {
  TraceSlot slot;
  uint64_t start;
  uint64_t child_ns;
} TraceFrame;

static TraceFrame trace_stack[TRACE_MAX_DEPTH];
static int trace_depth = 0;

static FILE *trace_out = NULL;
static bool trace_reported = false;
static bool trace_initialized = false;
static uint64_t trace_session_start_ns = 0;
static struct rusage trace_start_usage;

static uint64_t timeval_to_ns(struct timeval value) {
  return (uint64_t)value.tv_sec * UINT64_C(1000000000) +
         (uint64_t)value.tv_usec * UINT64_C(1000);
}

bool trace_push(TraceSlot slot) {
  if (trace_depth >= TRACE_MAX_DEPTH)
    return false;
  TraceFrame *f = &trace_stack[trace_depth++];
  f->slot = slot;
  f->start = trace_now();
  f->child_ns = 0;
  return true;
}

// Accounts for one scope exit. The top of the stack is always this scope,
// because the macro pushes and pops in matching order.
void trace_scope_exit(TraceScope *ts) {
  if (!ts->active || trace_depth <= 0)
    return;

  TraceFrame *f = &trace_stack[trace_depth - 1];
  uint64_t now = trace_now();
  uint64_t elapsed = now > f->start ? now - f->start : 0;
  uint64_t self = elapsed > f->child_ns ? elapsed - f->child_ns : 0;

  trace_total[f->slot] += elapsed;
  trace_self[f->slot] += self;
  trace_calls[f->slot]++;
  if (f->slot == TRACE_FRAME &&
      trace_frame_sample_count < TRACE_FRAME_SAMPLE_CAP)
    trace_frame_samples[trace_frame_sample_count++] = elapsed;

  trace_depth--;
  // Charge this scope's inclusive time to the parent, so the parent's self
  // time excludes it.
  if (trace_depth > 0)
    trace_stack[trace_depth - 1].child_ns += elapsed;
}

void trace_frame_done(void) { trace_frames++; }

void trace_engine_frame(const TraceEngineFrame *frame) {
  if (!frame)
    return;
  engine_frames++;
  engine_begin_fence_wait_ns += frame->begin_fence_wait_ns;
  engine_geometry_upload_ns += frame->geometry_upload_ns;
  engine_acquire_image_ns += frame->acquire_image_ns;
  engine_image_fence_wait_ns += frame->image_fence_wait_ns;
  engine_command_record_ns += frame->command_record_ns;
  engine_queue_submit_ns += frame->queue_submit_ns;
  engine_queue_present_ns += frame->queue_present_ns;
  engine_vertex2d_data_bytes += frame->vertex2d_data_bytes;
  engine_vertex2d_count += frame->vertex2d_count;
}

static int cmp_desc(const void *a, const void *b) {
  uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
  return (x < y) - (x > y);
}

static int cmp_u64(const void *a, const void *b) {
  uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
  return (x > y) - (x < y);
}

static uint64_t percentile_u64(const uint64_t *sorted, size_t count, double q) {
  if (!count)
    return 0;
  size_t index = (size_t)((double)(count - 1) * q + 0.5);
  if (index >= count)
    index = count - 1;
  return sorted[index];
}

static void trace_report_frame_latency(FILE *out) {
  uint64_t p50 = 0;
  uint64_t p95 = 0;
  uint64_t p99 = 0;
  uint64_t worst = 0;
  if (trace_frame_sample_count) {
    qsort(trace_frame_samples, trace_frame_sample_count,
          sizeof(*trace_frame_samples), cmp_u64);
    p50 = percentile_u64(trace_frame_samples, trace_frame_sample_count, 0.50);
    p95 = percentile_u64(trace_frame_samples, trace_frame_sample_count, 0.95);
    p99 = percentile_u64(trace_frame_samples, trace_frame_sample_count, 0.99);
    worst = trace_frame_samples[trace_frame_sample_count - 1];
    fprintf(out, "\n-- frame latency --\n");
    fprintf(out,
            "samples=%zu p50=%.3fms p95=%.3fms p99=%.3fms worst=%.3fms "
            "throughput_p50=%.1ffps\n",
            trace_frame_sample_count, p50 / 1e6, p95 / 1e6, p99 / 1e6,
            worst / 1e6, p50 ? 1e9 / (double)p50 : 0.0);
  }

  const char *json_path = getenv("GLEMAX_TRACE_JSON");
  if (json_path && *json_path) {
    FILE *json = fopen(json_path, "w");
    if (json) {
      fprintf(json,
              "{\n  \"frames\": %llu,\n  \"samples\": %zu,\n"
              "  \"frame_ns\": {\"p50\": %llu, \"p95\": %llu, \"p99\": %llu, "
              "\"max\": %llu},\n"
              "  \"throughput_fps_p50\": %.6f,\n  \"scopes\": {\n",
              (unsigned long long)trace_frames, trace_frame_sample_count,
              (unsigned long long)p50, (unsigned long long)p95,
              (unsigned long long)p99, (unsigned long long)worst,
              p50 ? 1e9 / (double)p50 : 0.0);
      bool first_scope = true;
      for (int i = 0; i < TRACE__COUNT; i++) {
        if (!trace_calls[i])
          continue;
        fprintf(json,
                "%s    \"%s\": {\"self_ns\": %llu, \"total_ns\": %llu, "
                "\"calls\": %llu}",
                first_scope ? "" : ",\n", trace_names[i],
                (unsigned long long)trace_self[i],
                (unsigned long long)trace_total[i],
                (unsigned long long)trace_calls[i]);
        first_scope = false;
      }
      fprintf(
          json,
          "\n  },\n  \"engine_frame\": {\n"
          "    \"frames\": %llu,\n"
          "    \"timing_ns_per_frame\": {"
          "\"begin_fence_wait\": %.1f, \"geometry_upload\": %.1f, "
          "\"acquire_image\": %.1f, \"image_fence_wait\": %.1f, "
          "\"command_record\": %.1f, \"queue_submit\": %.1f, "
          "\"queue_present\": %.1f},\n"
          "    \"vertex2d_data_bytes_per_frame\": %.1f,\n"
          "    \"vertex2d_count_per_frame\": %.1f\n"
          "  }\n}\n",
          (unsigned long long)engine_frames,
          engine_frames ? (double)engine_begin_fence_wait_ns / engine_frames
                        : 0.0,
          engine_frames ? (double)engine_geometry_upload_ns / engine_frames
                        : 0.0,
          engine_frames ? (double)engine_acquire_image_ns / engine_frames : 0.0,
          engine_frames ? (double)engine_image_fence_wait_ns / engine_frames
                        : 0.0,
          engine_frames ? (double)engine_command_record_ns / engine_frames
                        : 0.0,
          engine_frames ? (double)engine_queue_submit_ns / engine_frames : 0.0,
          engine_frames ? (double)engine_queue_present_ns / engine_frames : 0.0,
          engine_frames ? (double)engine_vertex2d_data_bytes / engine_frames
                        : 0.0,
          engine_frames ? (double)engine_vertex2d_count / engine_frames : 0.0);
      fclose(json);
    }
  }
}

void trace_report(void) {
  if (!glemax_trace_enabled || trace_reported)
    return;
  trace_reported = true;

  FILE *out = trace_out ? trace_out : stderr;
  uint64_t frames = trace_frames ? trace_frames : 1;
  struct rusage end_usage = {0};
  (void)getrusage(RUSAGE_SELF, &end_usage);
  uint64_t elapsed_ns =
      trace_session_start_ns ? trace_now() - trace_session_start_ns : 0;
  uint64_t user_ns = timeval_to_ns(end_usage.ru_utime) -
                     timeval_to_ns(trace_start_usage.ru_utime);
  uint64_t system_ns = timeval_to_ns(end_usage.ru_stime) -
                       timeval_to_ns(trace_start_usage.ru_stime);

  uint64_t total_self = 0;
  for (int i = 0; i < TRACE__COUNT; i++)
    total_self += trace_self[i];

  fprintf(out, "\n=== glemax trace ===\n");
  fprintf(out, "frames: %llu   (clock_gettime MONOTONIC)\n",
          (unsigned long long)trace_frames);
  fprintf(out,
          "session: wall_ms=%.3f user_ms=%.3f system_ms=%.3f "
          "peak_rss_kib=%ld\n",
          (double)elapsed_ns / 1e6, (double)user_ns / 1e6,
          (double)system_ns / 1e6, end_usage.ru_maxrss);
  if (trace_depth != 0)
    fprintf(out, "WARNING: %d scopes still open at exit\n", trace_depth);

  fprintf(out, "\n-- self time (exclusive; this is what to optimize) --\n");
  fprintf(out, "%-24s %13s %7s %11s %10s %11s %9s\n", "scope", "self_ms", "pct",
          "self_us/frm", "calls", "us/call", "calls/frm");

  // Sort a snapshot of indices by self time so the report is ordered.
  int order[TRACE__COUNT];
  for (int i = 0; i < TRACE__COUNT; i++)
    order[i] = i;
  for (int i = 1; i < TRACE__COUNT; i++) { // insertion sort, n is tiny
    int key = order[i], j = i - 1;
    while (j >= 0 && trace_self[order[j]] < trace_self[key]) {
      order[j + 1] = order[j];
      j--;
    }
    order[j + 1] = key;
  }
  (void)cmp_desc;

  for (int k = 0; k < TRACE__COUNT; k++) {
    int i = order[k];
    if (trace_calls[i] == 0)
      continue;
    double ms = (double)trace_self[i] / 1e6;
    double pct =
        total_self ? 100.0 * (double)trace_self[i] / (double)total_self : 0.0;
    double us_frame = (double)trace_self[i] / 1000.0 / (double)frames;
    double us_call = (double)trace_self[i] / (double)trace_calls[i] / 1000.0;
    double calls_frame = (double)trace_calls[i] / (double)frames;
    fprintf(out, "%-24s %13.3f %6.2f%% %11.2f %10llu %11.3f %9.2f\n",
            trace_names[i], ms, pct, us_frame,
            (unsigned long long)trace_calls[i], us_call, calls_frame);
  }

  trace_report_frame_latency(out);

  fprintf(out, "\n-- inclusive time --\n");
  fprintf(out, "%-24s %13s %11s %10s\n", "scope", "total_ms", "us/frm",
          "calls");
  for (int i = 0; i < TRACE__COUNT; i++) {
    if (trace_calls[i] == 0)
      continue;
    fprintf(out, "%-24s %13.3f %11.2f %10llu\n", trace_names[i],
            (double)trace_total[i] / 1e6,
            (double)trace_total[i] / 1000.0 / (double)frames,
            (unsigned long long)trace_calls[i]);
  }

#ifndef GLEMAX_TRACE_NO_NATIVE_PROFILER
  profiler_native_append(out);
#endif

  if (out != stderr)
    fclose(out);
  fflush(stderr);
}

// Profiling runs are normally killed by `timeout`, so report on the signal
// instead of losing everything.
static void trace_signal_handler(int sig) {
  trace_report();
  _exit(sig == SIGINT ? 130 : 143);
}

void trace_init(void) {
  if (trace_initialized)
    return;
  trace_initialized = true;
  const char *env = getenv("GLEMAX_TRACE");
  if (!env || !*env || !strcmp(env, "0"))
    return;
  glemax_trace_enabled = true;
#ifndef GLEMAX_TRACE_NO_NATIVE_PROFILER
  (void)profiler_native_cpu_start(UINT64_C(1000000));
  (void)profiler_native_memory_start();
#endif
  trace_session_start_ns = trace_now();
  (void)getrusage(RUSAGE_SELF, &trace_start_usage);

  const char *path = getenv("GLEMAX_TRACE_FILE");
  if (path && *path) {
    trace_out = fopen(path, "w");
    if (!trace_out)
      fprintf(stderr, "trace: cannot open %s, using stderr\n", path);
  }

  struct sigaction sa = {0};
  sa.sa_handler = trace_signal_handler;
  sigemptyset(&sa.sa_mask);
  sigaction(SIGINT, &sa, NULL);
  sigaction(SIGTERM, &sa, NULL);
}
