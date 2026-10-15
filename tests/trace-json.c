#include "trace.h"

#include <stdint.h>

int main(int argc, char **argv) {
  (void)argv;
  trace_init();
  if (argc > 1) {
    {
      TRACE_SCOPE(TRACE_FIND_FILE);
      volatile uint64_t sink = 0;
      for (uint64_t i = 0; i < 2000; i++)
        sink += i;
      (void)sink;
    }
    trace_report();
    return 0;
  }

  for (int frame = 0; frame < 8; frame++) {
    {
      TRACE_SCOPE(TRACE_FRAME);
      {
        TRACE_SCOPE(TRACE_REDISPLAY_PREP);
        volatile uint64_t sink = 0;
        for (uint64_t i = 0; i < 2000; i++)
          sink += i;
        (void)sink;
      }
      {
        TRACE_SCOPE(TRACE_LINE_METRICS);
        volatile uint64_t sink = 1;
        for (uint64_t i = 1; i < 1000; i++)
          sink ^= i;
        (void)sink;
      }
    }
    trace_engine_frame(&(TraceEngineFrame){
        .begin_fence_wait_ns = 10,
        .geometry_upload_ns = 20,
        .acquire_image_ns = 30,
        .vertex2d_data_bytes = 4096,
        .vertex2d_count = 24,
    });
    trace_frame_done();
  }
  trace_report();
  return 0;
}
