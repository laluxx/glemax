#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p build/tests
bin=build/tests/trace-json
json=build/tests/trace-json.out.json
log=build/tests/trace-json.out.log
batch_json=build/tests/trace-json.batch.json
batch_log=build/tests/trace-json.batch.log
${CC:-cc} -D_DEFAULT_SOURCE -DGLEMAX_TRACE_NO_NATIVE_PROFILER \
  -std=c23 -Wall -Wextra -Werror -Isrc \
  src/trace.c tests/trace-json.c -o "$bin"
GLEMAX_TRACE=1 GLEMAX_TRACE_JSON="$json" GLEMAX_TRACE_FILE="$log" "$bin"
GLEMAX_TRACE=1 GLEMAX_TRACE_JSON="$batch_json" \
  GLEMAX_TRACE_FILE="$batch_log" "$bin" no-frames
python3 - "$json" "$batch_json" <<'PY'
import json, sys
p = json.load(open(sys.argv[1]))
assert p["frames"] == 8
assert p["samples"] == 8
assert p["frame_ns"]["p50"] > 0
for name in ("frame", "redisplay_prepare", "line_metrics"):
    scope = p["scopes"][name]
    assert scope["calls"] > 0
    assert scope["total_ns"] >= scope["self_ns"]
engine = p["engine_frame"]
assert engine["frames"] == 8
assert engine["timing_ns_per_frame"]["geometry_upload"] == 20
assert engine["vertex2d_data_bytes_per_frame"] == 4096
assert engine["vertex2d_count_per_frame"] == 24
batch = json.load(open(sys.argv[2]))
assert batch["frames"] == 0
assert batch["samples"] == 0
assert batch["frame_ns"] == {"p50": 0, "p95": 0, "p99": 0, "max": 0}
assert batch["scopes"]["find_file"]["calls"] == 1
assert batch["scopes"]["find_file"]["total_ns"] >= batch["scopes"]["find_file"]["self_ns"]
assert batch["engine_frame"]["frames"] == 0
print("trace JSON schema: ok")
PY
