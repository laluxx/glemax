# Cycle 2 — prepared redisplay and boundary hardening

## Goal

Cycle 1 removed the accidental 60 Hz ceiling and obvious per-run costs. Cycle 2
starts the architectural change proposed at the end of that cycle: make
`draw_buffer()` consume prepared state instead of repeatedly discovering text
property topology during every frame, while tightening the MonadC boundary and
turning the render benchmark into a diagnostic system rather than a single FPS
number.

## Redisplay changes

### Persistent per-window render plans

Added `src/render_plan.[ch]`. A `RenderPlan` stores immutable face runs over a
prepared character range. Its semantic key contains:

- buffer identity;
- buffer edit serial;
- text-property generation;
- face/theme generation;
- text scale;
- cached range.

An idle redisplay with unchanged generations is a cache hit. A small downward
scroll can append only the newly exposed tail. Cache retention is bounded to
avoid unbounded growth during a long scrolling session. Allocation failure
leaves the normal direct property resolver available as the fallback.

`draw_buffer()` now prepares this topology before layout and uses the same runs
for line metric discovery and the actual face walk. This is deliberately the
first display-list layer, not a replacement renderer. The hand-tuned glyph and
Obsidian submission code remains intact.

### Explicit invalidation

`TextPropStore` now has a monotonic semantic generation. Property mutations bump
it; lazy coordinate materialization does not. `faces.c` exposes a monotonic
render generation after face inheritance/resolution. Buffer text edits continue
to use `Buffer.edit_serial`. These are the invariants that determine whether a
prepared plan is reusable.

### Display-property fast path

The old draw path could invoke `next-single-property-change` for `display` even
on buffers containing tens of thousands of unrelated face/property spans. A
window now caches whether the current buffer/property generation contains any
`display` property at all. The overwhelmingly common source-buffer case skips
the per-frame display-property scan entirely.

### Multi-window correctness

`draw_buffer()` was calling `textprop_set_viewport(current_buffer, ...)` while
rendering an explicit `buffer`. A non-selected window displaying another buffer
therefore updated the wrong lazy property store. The call now targets the
buffer actually being drawn.

## Performance instrumentation

Trace scopes now include:

- `redisplay_prepare`;
- `line_metrics`;
- `display_property_scan`.

Trace JSON includes all used scopes with self time, inclusive time, and call
counts. `tests/trace-json.sh` executes the real tracer and parses the resulting
JSON so the benchmark runner cannot silently drift away from the trace schema.

The render lab now includes six real-GUI workloads. In addition to the four
static Cycle 1 cases it has:

- `dense-faces-scroll`: continuous viewport motion through character-granular
  face runs;
- `dense-faces-edit`: repeated edits that intentionally invalidate prepared
  redisplay state.

The runner records median per-frame preparation, line-metric, display-property,
`draw_buffer`, and property-lookup costs as well as frame p50/p95/p99/max.

## Monad embedding boundary

The public table is now ABI v2 while preserving the entire v1 prefix. v2 adds:

- capability bits;
- structured eval/eval-quiet/load results;
- status + image-owned diagnostic text.

Private MonadC source/tooling include paths are no longer global `CFLAGS`. Only
`monad_image.o` receives them. `tests/monadc-private-boundary.sh` fails if another
Glemax source begins including `live_eval.h`, `runtime.h`, or QTT private headers,
or if private include paths leak back into global flags.

The remaining dependency is real and intentionally not disguised: the bridge
still understands MonadC runtime/compiler representation and the link still uses
MonadC private artifacts. Finishing that layer requires public APIs in MonadC; it
should be fixed there, not by teaching more Glemax code about compiler internals.

## Robustness fixes

- newline-cache rebuild keeps the old allocation unless growth succeeds;
- wrap-cache growth does the same and invalidates safely on failure/overflow;
- modeline string/span growth has overflow-safe allocation arithmetic;
- non-positive `tab-width` is normalized before render geometry;
- EOB cursor rendering falls back to the default font when face font resolution
  fails;
- render-plan retention arithmetic is overflow-safe.

These are covered by `tests/render-robustness.sh` plus the existing structural
contracts.

## Validation possible in the isolated handoff

The self-contained Cycle 2 suite passes:

    make test-render-scheduler test-render-plan test-trace-json \
         test-embed-abi-header test-architecture-contracts
    python3 -m unittest discover -s tests/bench -p test_runner.py
    tests/mon-source-purity.sh
    tests/build-purity.sh
    make test-debugger-report

The full editor and the real GUI benchmark still cannot be linked in this archive
because the required sibling `../monadc` and `../obsidian` checkouts are absent.
No FPS improvement is fabricated. On the normal checkout the measurement is:

    make
    make bench-render

Preserve the resulting `build/render-bench/results.json`; subsequent cycles can
use `tests/render/run.py --baseline <file>` as a regression gate.

## Assessment

This cycle changes the direction of the hot path rather than merely shaving more
instructions from a monolithic `draw_buffer()`. The important property is that
semantic discovery now has a durable cache boundary with explicit generations.
That gives the next cycles somewhere clean to move layout work to.

It is not yet a full display list. Glyph selection, horizontal layout, region/
cursor decoration, wrapping, background/box aggregation, and final Obsidian
submission still coexist inside `draw_buffer()`. Splitting those pieces before
the cache keys and benchmark attribution existed would have been a refactor with
no proof that it helped. Now it can be incremental and measurable.

## Next cycle

1. Evolve `RenderPlan` into prepared visible-line records with pre-resolved
   font/face runs and line geometry.
2. Add explicit damage generations so cursor/blink/modeline-only changes do not
   force text layout work.
3. Replace random-access text-property queries during plan construction with a
   monotonic property cursor/iterator. This is also the right place to formally
   handle overlapping/nested property intervals rather than relying on fragile
   point-query assumptions.
4. Split layout/decorations/submission into testable units while keeping the
   existing low-level renderer and batching code.
5. Add scroll/edit/idle benchmark assertions for preparation cache-hit/rebuild
   rates, not only time.
6. In the sibling MonadC project, expose a public value-conversion/introspection
   SDK so `monad_image.c` can stop including `RuntimeValue`, `Type`, closure, and
   `dep.o` internals. Conversion failures should become structured failures,
   never ordinary `nil`/truthy program values.
