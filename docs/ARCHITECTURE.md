# Glemax source and performance architecture

The root is intentionally small. Editor/runtime C implementation lives in
`src/`; stable external C headers live in `include/glemax/`; Monad source lives
in `lisp/`; tests live in `tests/`; all generated objects and benchmark output
live in `build/`. Glemax itself is linked directly; this tree does not build a
local static archive.

## Rendering boundary

`event_loop.c` is the only event loop: `main.c` runs it for the editor and
`minibuf.c` for every recursive edit. It draws when something changed and sleeps
otherwise. Window events (counted by the engine, `obs_event_count`) and timers that
ran are noticed there; code that draws something depending on the time, such as a
blinking cursor, an animated shader or a message that expires, says with
`redraw_at` when that changes next. **Drawing something new that moves therefore
needs a call of `redraw_at` or `redraw_soon`.** The Lisp timer handler tells when it
is due next, so it is not polled either. Other threads call `event_loop_wake`.

A change is shown at once; further ones wait for the display's next frame, so a held
key never queues more frames than can be seen. The `%F` of the mode line is how many
frames could be drawn in a second. To measure throughput, frames follow each other
without a pause with `GLEMAX_CONTINUOUS_REDRAW=1` or `GLEMAX_BENCH_SECONDS`;
`GLEMAX_MAX_FPS=N` draws all the time at that rate.

Redisplay now has a first prepared-data boundary:

    Buffer/text properties
        -> per-window RenderPlan (immutable face-run topology)
        -> line geometry / decoration
        -> glyph and primitive submission

`RenderPlan` is keyed by buffer identity, edit serial, text-property generation,
face/theme generation, text scale, and covered character range. An unchanged
window therefore reuses its prepared face runs with no property rediscovery.
Sequential downward scrolling extends the cached tail when possible instead of
rebuilding the visible topology from scratch; retention is bounded so scrolling
does not turn the cache into another copy of the full property store.

`draw_buffer()` still owns too much layout work, but its hot path now follows
these rules:

1. never cross the Monad reflection boundary per glyph or per face run;
2. resolve text scale once per buffer draw and cache scaled fonts by face id;
3. prepare face-run topology once per semantic generation and reuse it for both
   line geometry and rendering;
4. cache the common "no display property exists" fact per window/property
   generation instead of scanning the complete property store every frame;
5. scan each visible line once for maximum font height + box topology;
6. default shader-id-0 glyphs skip line/column metadata needed only by opt-in
   shaders/edit events.

The next rendering boundary is a fuller visible-line display list: resolved
glyph/font runs, decoration runs, damage generations, and submission-ready
geometry. `draw_buffer()` should eventually submit prepared state rather than
discovering editor semantics while drawing.

## Property/cache generations

`TextPropStore.generation` changes on semantic property mutation. Buffer edits
remain keyed separately by `Buffer.edit_serial`, so materializing the lazy
text-property suffix does not invalidate prepared redisplay merely because its
stored coordinates were normalized. Face/theme resolution has a separate
`face_render_generation()`. These generations make invalidation explicit and
conservative.

Window-local display-property presence is also keyed by buffer identity and
property generation. This matters for property-heavy source buffers: absence of
`display` is established once after a mutation, not rediscovered through a
suffix scan on every frame.

## Performance contract

`GLEMAX_TRACE=1` enables nested self/inclusive profiling. Full frame samples
report p50/p95/p99/worst latency. Setting `GLEMAX_TRACE_JSON=/path/result.json`
produces machine-readable per-scope `self_ns`, `total_ns`, and call counts even
in batch runs with no rendered frames; frame and engine statistics are zero in
that case. File visits are split into `find_file`, `find_file_read`,
`find_file_rope_insert`, and `find_file_hook` so source opening can be
attributed to I/O, rope population, or mode hooks. Buffer edits additionally
separate validation, deleted-text capture, rope/property/marker work, cache and
position updates, cursor-mode lookup, and blink reset. Set
`GLEMAX_MODULE_TIMINGS=1` to print wall time per loaded `.mon` module. The
trace JSON regression exercises both frame and no-frame reports.

`make bench-render` drives the real GUI path through six workloads:

- ordinary plain source text;
- character-granular alternating faces;
- dense arbitrary non-face properties plus faces;
- boxed/bold/italic/warning/error geometry;
- continuous scrolling through a character-fragmented buffer;
- continuous editing that repeatedly invalidates redisplay state.

`tests/render/run.py --baseline ...` supplies a p50 regression gate. It also
aggregates per-frame costs for `redisplay_prepare`, `line_metrics`,
`display_property_scan`, `draw_buffer`, and `get_text_property`, so future cycles
can distinguish preparation cost from submission cost.

## ABI boundary

`include/glemax/embed_abi.h` is the append-only opaque control ABI for the
persistent Monad image. ABI v1 established the stable table prefix. ABI v2
preserves that prefix byte-for-byte, adds capability discovery, and adds
structured eval/load results (`status + diagnostic`) without forcing old callers
to change. Consumers use `struct_size` feature tests before accessing suffix
fields.

MonadC private include paths are no longer global compiler flags. Only
`src/monad_image.c` receives them, and an architecture contract rejects private
MonadC header inclusion from any other Glemax translation unit. Public Monad
SDK headers remain globally available.

This is intentionally an intermediate boundary. `monad_image.c` still knows
`RuntimeValue`, compiler `Type`, closure internals, and the link still consumes
MonadC's `dep.o`/archives. Removing those requires the sibling MonadC tree to
export the corresponding public embedding operations; Glemax should not clone
those internals locally.

## Failure/robustness rules

Renderer-adjacent caches use temporary `realloc` pointers and preserve their old
storage on allocation failure. Newline and wrap caches invalidate cleanly if
they cannot grow. EOB cursor rendering falls back to the default font if a face
font cannot be resolved, and rendering normalizes invalid/non-positive
`tab-width` before computing tab geometry. Structural tests protect these
contracts.

## Fontifying, folding and overlays

`fontify.c` is `jit-lock`: before a window is laid out, the registered functions see the
lines that are about to be shown and have not been seen since they changed. They run
inside redisplay, so what they do for one changed line is paid with every key.

`overlay.c` keeps overlays in the order of their starts. `rows.c` answers what is hidden
(`invisible`, from text or overlays) and where rows are; drawing, scrolling and motion all
ask it. **A search for the next change of a property must have a limit**
(`char_property_next_change`, `next_hidden`): without one it goes through the rest of the
file when nothing is there, for each run of each line.
