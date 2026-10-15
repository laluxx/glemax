# Cycle 4: valid render measurements and direct-mapped 2D geometry

## Measurement correction

The Cycle 3 benchmark was invalid. Its scenario files called `erase-buffer`,
which is not bound in the Monad image. The old runner accepted a zero exit code
without checking that the scenario had populated the buffer, so those samples
measured an empty scratch buffer. The Cycle 3 timing table and
`docs/perf/cycle3-final.json` are retained only as history and must not be used
for performance claims.

The runner now loads a scenario in a fresh `-Q` image, checks a readiness
expression that requires a populated buffer, requires a complete engine frame
profile, and fails on missing output. Startup gets a configurable 90-second
budget so scenario setup is not confused with measurement duration. It records
the median per-frame costs for all active renderer trace scopes, call counts,
and Obsidian's acquire, wait, record, submit, present, geometry, and payload
metrics. The six workloads cover plain text, per-character faces, overlapping
properties, mixed boxed/bold/italic/warning/error faces, dense scrolling, and
dense editing.

## Obsidian 2D streaming

The renderer previously kept a `MAX_VERTICES` global `Vertex2D` array and
allocated one equally large mapped Vulkan buffer for every frame slot. Each
frame then copied the emitted payload into the mapped buffer. At the measured
workloads that redundant copy cost about 55–110 microseconds per frame; the
fixed capacity also reserved hundreds of megabytes per frame slot despite
ordinary frames using roughly 1–2 MiB.

2D output now writes into a small host-coherent mapped buffer owned by the
active frame slot. Capacity grows geometrically, is bounded by `MAX_VERTICES`,
and preserves already-emitted vertices if growth is needed during a frame. The
old slot is replaced only after that slot's fence has completed. This removes
the full-frame copy and the oversized 2D staging allocation. Capacity growth
has a standalone boundary test, and the architecture contract rejects a copy
inside `renderer2D_upload()`.

## Completion display mode

`describe-variable` now passes a typed marginalia presentation mode directly
to its completion read. The mode stays active for that full interactive read
and is restored afterward, including for nested minibuffer reads. `display_completions`
uses that explicit mode when generating rows and applying the type, value, and
documentation faces. This removes the old setter/toggle pair, whose effect was
implicit state outside the completion operation. `describe-face` uses the same
scoped API for candidate previews.

The architecture contract checks that `describe-variable` selects the mode,
the completion renderer formats each candidate, and all three marginalia face
spans remain present. A live visual check of this prompt was not completed:
the Wayland automation probe did not acquire the editor window, so it could
not safely send keys without risking input to the user's active application.
The renderer benchmark itself runs through its own GUI path and completed on
Wayland.

The colored annotations also depended on six custom faces declared in
`init.mon`. Those faces are absent in `-Q` and no-init sessions, so face lookup
returned `-1` and the annotations fell back to the unstyled base face. The
completion renderer now falls back to built-in font-lock type, string, number,
comment, documentation, and variable faces whenever a custom Marginalia face
is unavailable. This keeps the value and documentation fields colored
independently of the user's init file.

## Valid before/after data

The comparison uses the same six GUI scenarios with three repeats on the
current Wayland desktop (Hyprland, 2560x1440 at 120 Hz, NVIDIA GeForce RTX
3060). Data is stored in `docs/perf/cycle4-valid-before.json` and
`docs/perf/cycle4-valid-after.json`.

| Scenario | CPU frame p50 before | CPU frame p50 after | Change | `draw_buffer` before | `draw_buffer` after |
| --- | ---: | ---: | ---: | ---: | ---: |
| Plain | 0.293 ms | 0.266 ms | -9.1% | 117.2 µs | 115.8 µs |
| Dense faces | 0.298 ms | 0.244 ms | -18.2% | 115.0 µs | 119.4 µs |
| Multiple properties | 0.311 ms | 0.264 ms | -15.3% | 128.8 µs | 137.9 µs |
| Boxed mixed | 0.423 ms | 0.401 ms | -5.3% | 184.9 µs | 196.4 µs |
| Dense scrolling | 0.340 ms | 0.281 ms | -17.3% | 132.5 µs | 135.9 µs |
| Dense editing | 0.336 ms | 0.275 ms | -18.0% | 132.6 µs | 134.6 µs |

The measured geometry-copy stage fell from 55–110 µs to about 0.1 µs per
frame. The `Vertex2D` payload size is unchanged. `draw_buffer()` is 1–9% slower
in five workloads, which is consistent with emitting into mapped host memory
instead of a cacheable staging array; total CPU frame p50 nevertheless fell in
all six. These numbers measure CPU-side frame production and Vulkan submission.
They are not compositor-present FPS, and do not alone explain or prove a fix
for a visually observed 50 FPS.

## Validation and remaining work

Focused scheduler, render-plan, wrap-index, trace JSON, render-runner,
architecture, face-data, completion-core, debugger-report, and Obsidian
capacity tests pass. `make clean && make -j && make INSTALL_DIR=/home/l/.local
install` completed, followed by a rebuild/install after the final engine header
change. `make asan` builds, and the variable-value, variable-documentation, and
face-description fixtures pass under ASan/UBSan.

The full `make test` gate reaches the Emacs differential suite and exits 1 on
the known `api-arity` case: Glemax accepts zero-argument `delete-region` and
`kill-region` calls where Emacs signals a wrong-number-of-arguments error. The
other nine differential assertions pass; `api-present` and `indexing` remain
intentional survey differences. This cycle does not change or mask that Monad
arity boundary, so the full-validation checkbox stays open.

## Opinion and next work

The direct-mapped stream is a real measured improvement, but the data also
shows the remaining CPU cost is primarily in Glemax's `draw_buffer()` and
Obsidian's command/present path, not the removed copy. The small regression in
`draw_buffer()` deserves a targeted profile before making more renderer data
structures write-combined. Next, measure glyph lookup, face/property traversal,
and font load/zoom separately; optimize font-registry lookup and define a
bounded warm-font policy from observed zoom sizes. Add a Wayland-safe visual
completion regression that can inspect the populated `*Completions*` rows and
their face properties without stealing focus from the user's desktop. Continue
the retained-line/damage work only after those per-scope profiles identify its
expected gain.
