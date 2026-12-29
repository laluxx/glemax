# Cycle 1 — rendering and architecture stabilization

## Why this cycle exists

The post-`c752f51` tree acquired a visible ~50–60 FPS regression despite the
previous pushed renderer being hand-verified as fast.  The first job of this
cycle was therefore to separate *presentation policy* from renderer throughput
and then remove avoidable work from `draw_buffer()` before doing wider cleanup.

## Findings

1. The new main loop contained an unconditional `1/60` frame deadline.  This
   imposed a 60 Hz presentation ceiling even when rendering could run faster.
2. Text scaling made `get_buffer_face_font()` cross the buffer-local/global
   language-value path, calculate `powf()`, and consult the font registry for
   every face-run lookup, including line pre-scans.
3. Property-heavy lines were scanned separately for maximum font height and
   boxed faces before being traversed again for drawing.
4. Ordinary shader-id-0 glyphs were still paying line/column metadata costs
   needed only by opt-in face shaders/edit events.
5. Window deletion had a few raw-free paths capable of bypassing language
   wrapper invalidation.
6. The source root had become too flat for the size of the editor.

## Changes

- (Superseded: see "Rendering boundary" in `ARCHITECTURE.md`; the editor now draws only
  what changed.) Rendering is uncapped by default again.  `GLEMAX_MAX_FPS=N` explicitly opts
  into a ceiling; timer cadence is separately controlled by `GLEMAX_TIMER_HZ`.
- Added `RenderFontCache`: buffer scale is resolved once per draw and scaled
  fonts are cached by face id for the frame.
- Unified line geometry/property pre-scans into `measure_line_render_metrics()`.
- Added a shader-id-0 fast path that avoids expensive positional metadata.
- Added frame latency capture (p50/p95/p99/worst) and JSON trace output.
- Added a real GUI rendering laboratory with plain, dense-face,
  multi-property, and boxed/mixed scenarios plus baseline regression gating.
- Moved implementation C/H files under `src/`; public ABI headers live under
  `include/glemax/`; generated objects live under `build/`.
- Kept automatic all-core Make parallelism and moved object/test products out
  of the source tree.  Glemax does not build a local static archive.
- Added a versioned opaque `GlemaxEmbedABI` v1 surface.
- Routed remaining window destruction paths through `window_destroy()`.
- Corrected `lisp_is_bool`, which previously classified almost every
  non-symbol value as boolean.
- Added structural contracts for source layout, window lifetime, scheduler and
  rendering hot-path invariants.

## Verification performed in this archive

Passed:

- `make test-render-scheduler test-embed-abi-header test-architecture-contracts`
- benchmark-runner Python unit tests (15 tests)
- `tests/mon-source-purity.sh`
- `tests/build-purity.sh`
- standalone strict compilation of `src/trace.c` and `src/render_scheduler.c`
- `make test-debugger-report` after source-layout migration

The full editor and GUI benchmark cannot be linked inside this isolated archive
because its required sibling checkouts `../monadc` and `../obsidian` are not
present here.  No fabricated FPS figure is recorded.  On the normal checkout,
run:

    make -j
    make bench-render

Then preserve `build/render-bench/results.json` as a baseline and gate later
changes with:

    python3 tests/render/run.py --baseline <baseline.json>

## Next architectural pressure

The next cycle should move from *removing obvious rendering regressions* to
*making redisplay intrinsically cheaper*: build a prepared visible-line/display
list representation, make text-property/face iteration cursor-based instead of
re-querying at each run boundary, introduce explicit dirty/damage generations,
and move more font/glyph/face resolution out of submission.  In parallel, the
Monad boundary should stop exposing compiler/runtime-private structures and the
new v1 ABI should become the only editor-facing embedding contract.
