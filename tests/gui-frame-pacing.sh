#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
engine=$(CDPATH= cd -- "$root/../obsidian" && pwd)

grep -q 'RenderScheduler render_scheduler' "$root/src/main.c"
grep -q 'render_scheduler_frame_due' "$root/src/main.c"
grep -q 'GLEMAX_MAX_FPS' "$root/src/render_scheduler.c"
grep -q 'frame_interval <= 0.0' "$root/src/render_scheduler.c"
grep -q 'void obs_wait_events_timeout' "$engine/src/platform/window.h"
grep -q 'glfwWaitEventsTimeout' "$engine/src/platform/window.c"

# The default must be uncapped. A hidden 60-Hz ceiling previously made the
# renderer appear to regress to roughly 50-60 FPS even when draw throughput
# was much higher.
if grep -Eq '1\.0[[:space:]]*/[[:space:]]*60\.0|60-Hz' "$root/src/main.c"; then
    echo "FAIL: main loop reintroduced a fixed 60-Hz presentation ceiling" >&2
    exit 1
fi

echo "ok: GUI scheduler is uncapped by default and explicit when capped"
