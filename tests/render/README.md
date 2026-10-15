# Rendering performance laboratory

This suite measures the **real GUI frame path**, not a synthetic text loop. Each
scenario builds its buffer before entering the GUI loop, verifies that the
visible buffer contains the workload, renders for two seconds
with uncapped presentation, and reads frame latency recorded by `TRACE_FRAME`.
The trace JSON also contains per-scope self/total time, so a regression can be
localized to redisplay preparation, line metrics, property lookup, draw_buffer,
or the renderer instead of being reduced to one FPS number.

The runner sets `GLEMAX_BENCH_SECONDS` so the editor exits through its normal
cleanup path after collecting frames. This avoids relying on editor timers,
which may themselves be delayed under a saturated render loop. Scenarios
intentionally stress different renderer invariants:

- `plain`: source-like text with no explicit property fragmentation.
- `dense-faces`: a face transition on every character, steady/idle viewport.
- `multi-properties`: dense metadata plus frequent face changes.
- `boxed-mixed`: boxes and mixed font/face geometry.
- `dense-faces-scroll`: character-granular faces while the viewport advances
  continuously; this exercises incremental render-plan extension.
- `dense-faces-edit`: the same dense topology while repeated inserts invalidate
  semantic generations; this measures rebuild cost rather than only cache hits.

Run `make bench-render`. Results go to `build/render-bench/results.json` and
contain p50/p95/p99/worst full-frame latency, median-frame throughput, selected
phase nanoseconds-per-frame, and per-frame self-time for every trace scope.
The engine profile separates frame-slot fence waits, geometry upload, swapchain
acquire and image-fence waits, command recording, queue submission, and present;
it also records 2D vertex count and payload bytes. Payload bytes describe the
geometry written into mapped memory; they are not reported as a GPU upload
after the direct-mapped stream optimization. The console shows the largest
scopes and engine stages so editor traversal can be compared with GPU submission
and synchronization.
Capture a known-good revision and gate a
later build with:

```sh
python3 tests/render/run.py --json /tmp/good.json
python3 tests/render/run.py --baseline /tmp/good.json --max-regression 0.10
```

The per-scenario timeout defaults to 90 seconds because building character
granular text-property workloads is itself intentionally expensive. The runner
also requires a completion marker and a populated current buffer before it
accepts a frame trace; skipped Monad modules cannot masquerade as an empty
buffer performance win.

The runner uses the current display. When `DISPLAY` is absent and `xvfb-run` is
installed, it starts a virtual X server automatically. Never set
`GLEMAX_MAX_FPS` for throughput measurements; the runner explicitly removes it.
The frame numbers are CPU-loop timings. On Wayland, the runner does not collect
compositor presentation feedback, so use a compositor-aware capture to compare
the displayed refresh rate with these CPU costs. The original Cycle 3 snapshot
was invalid because the fixtures did not populate their buffers. See the valid
Cycle 4 before/after data at `docs/perf/cycle4-valid-before.json` and
`docs/perf/cycle4-valid-after.json`, with analysis in
`docs/CYCLE-4-RENDERING.md`.
