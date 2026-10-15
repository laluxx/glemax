# Cycle 5: compact 2D vertex layout

## Measurement setup

The six validated GUI workloads were measured on the current Wayland desktop
with three repeats before and after the layout change. The baseline was
captured after rebuilding and relinking the exact Obsidian worktree, avoiding
the stale-library mismatch discovered during the rejected glyph-write
experiment. Raw data is in `docs/perf/cycle5-glyph-stream-before.json` and
`docs/perf/cycle5-vertex-compact-after.json`.

## Vertex layout change

`Vertex2D` was 192 bytes because its interleaved fields contained 16 bytes of
interior padding. It is now explicitly packed while retaining 16-byte record
alignment. All shader input offsets are derived from `offsetof`, and the
capacity test now includes the public renderer header and asserts the 176-byte
size and 16-byte alignment. The live vertex payload fell by 8.3% in every
workload (about 82–161 KiB per frame, depending on scene complexity). This
also reduces host writes and GPU vertex-fetch traffic without changing the
single-draw submission model.

The first attempted glyph-only sparse writes directly into mapped Vulkan
memory made `draw_buffer` slower and was discarded. Direct mapped writes are
not automatically faster than constructing the interleaved vertex records in
cacheable scratch memory and copying them. Its measurement was not retained as
a before/after claim because the baseline engine library had not yet been
rebuilt from the current source tree.

## Results

| Scenario | Frame p50 change | `draw_buffer` change | 2D bytes/frame |
| --- | ---: | ---: | ---: |
| Plain | -12.5% | -3.4% | -8.3% |
| Dense faces | +2.5% | +3.7% | -8.3% |
| Multiple properties | -2.2% | -0.9% | -8.3% |
| Boxed mixed | -6.9% | -3.8% | -8.3% |
| Dense scrolling | -1.2% | -0.8% | -8.3% |
| Dense editing | +2.7% | +1.8% | -8.3% |

Frame-time variation is mixed and small outside the plain and boxed cases;
the benchmark does not prove a general CPU-frame improvement from layout
packing alone. It does prove a stable 8.3% reduction in the 2D vertex payload
at the same vertex counts. Keep the compact layout for its lower memory
traffic and tighter ABI, but continue profiling before claiming a broad
latency win. The measurements are CPU frame production and renderer counters,
not compositor presentation FPS.

## Opinion and next work

Compacting a central renderer record is worthwhile even when a short benchmark
cannot separate its small CPU effect from present and fence timing noise. The
rejected sparse-write experiment also reinforced a useful rule: with mapped
GPU memory, fewer explicit bytes do not guarantee faster CPU stores.

## Validation and install

`make clean && make -j2 && make INSTALL_DIR=/home/l/.local install` completed
in `../obsidian`. Glemax then relinked successfully against that rebuilt
worktree. Renderer capacity, scheduler, plan, wrap-index, trace, completion
core, ABI, architecture, and hot-path tests pass. The ASan/UBSan build
completed, and the `describe-variable` value, documentation, and cache fixtures
passed under it.

The second full `make test` run ended with one differential failure:
`api-arity` reports zero-argument `delete-region` and `kill-region` as
accepted, while Emacs rejects them. The `api-present` and `indexing` cases are
survey-only expected differences. The validation gate remains open until the
arity discrepancy is fixed and the full suite passes.

The user also reported that broad `C-h v` completion rows had lost their
Marginalia columns on Wayland. I launched the freshly rebuilt Glemax under the
Wayland compositor through its XWayland backend, opened `C-h v`, requested the
broad completion list, and inspected the visible `*Completions*` buffer. The
candidate rows included the type, value, and documentation columns, and the
value/type colors were visible. The current source therefore renders the
marginalia in the fresh build; the report may concern an older running binary.
The existing suite still lacks an automated UI assertion for these rendered
rows and face spans, so that regression test remains open.

## Opinion and next work

The packed record is a sensible low-risk improvement: the GPU receives fewer
bytes at the same vertex count, while the measured CPU effect is too small and
mixed to support a general speed claim. Next, add a targeted glyph/vertex
emission profile and compositor-aware presentation measurement for Wayland.
Keep exploring a split common vertex stream plus per-primitive metadata only
if those profiles show material cost; that is a shader and renderer ABI
migration, not a casual struct edit. Also close the two concrete correctness
gates: the Monad dynamic primitive arity boundary and an automated UI
regression for C-h v Marginalia.

## Follow-up closure (2026-10-07)

The primitive arity boundary now carries the native procedure's name and
actual/minimum/maximum arity across the compiled callback trampoline. The
editor catch bridge re-raises that data as `wrong-number-of-args`, so
zero-argument `delete-region` and `kill-region` match Emacs rather than
silently returning nil. `tests/run.sh api-arity` passes all 11 assertions,
including under the ASan/UBSan build, and the complete `make test` gate passes
with only the existing `api-present` and `indexing` survey differences.

The broad `C-h v` completion report was reproduced as an automated GUI
regression in `tests/marginalia-ui.sh`, included by `make test-gui`. On the
Wayland desktop the test opens Glemax through XWayland, requests `C-h v`
completion, moves into the actual `*Completions*` window, and verifies the
`completion-show-help` candidate text plus the exact `marginalia-type`,
`marginalia-null`, and `marginalia-documentation` face IDs at their spans.
This checks the actual prepared completion buffer without relying on pixel
coordinates.
The GUI regression passes in the normal build. An additional ASan GUI attempt
did not produce its audit marker within the timeout; ASan validation covers
the changed arity path, while the real GUI test is covered by `make test-gui`.

The two Cycle 5 validation gates are now closed. The next rendering work should
still focus on per-phase glyph/vertex emission profiles and Wayland presentation
timing, since the compact vertex record reduced payload reliably but produced
mixed CPU frame changes.
