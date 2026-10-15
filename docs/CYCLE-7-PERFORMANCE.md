# Cycle 7: face lookup, Tree-sitter, and edit profiling

## Face-rendering profile

The real GUI benchmark `dense-faces-edit` exposed a repeated
`buffer_local_value` lookup for `face-remapping--resolved-alist` inside every
face-run query. Before the change, `textprop_face_remap_lookup` cost about
2.06 ms per frame. `draw_buffer` now resolves that alist once and reuses it
through render-plan construction. The same scope measured about 2.5 us per
frame afterward. The render-plan key includes the remapping-list identity,
and face-remap refresh increments the face generation, so changed mappings
cannot reuse runs resolved with the old mapping.

One-run `dense-faces-edit` measurements had similar total p50 frame latency
(6.57 ms before, 6.68 ms after); the evidence supports the remapping lookup
reduction, not a broad end-to-end frame-rate claim. Run the workload with:

```sh
python3 tests/render/run.py --repeat 3 --json /tmp/render.json dense-faces-edit
```

## Tree-sitter and edit profile

The edit workload opens `lisp/dired.mon` (49,062 characters), enters
`monad-mode`, and performs 100 insert/delete pairs around character 20,000.
Rebasing the cached character-to-`TSPoint` anchor reduced conversion time
from about 23.0 ms to 1.7–2.2 ms over 400 calls. Coalescing overlapping
incremental-highlight ranges reduced the range-query count from 18,802 to
about 202 and their total time from about 2.82 s to about 0.36 s. The
Tree-sitter parser remains the dominant cost at about 1.07 s for 202 parse
calls. Its input callback accounted for about 0.36 ms over 2,440 reads, so
larger read chunks are not a justified optimization.

Deleted text is now transferred into the undo record rather than copied a
second time. The ordinary undo-properties fixture and rope edit invariants
cover the affected semantics.

## Verification

- `make -j` — passed.
- `python3 tests/render/run.py --repeat 1 --json /tmp/glemax-face-remap-hoisted.json dense-faces-edit` — passed; populated GUI workload and frame trace observed.
- `./glemax --batch --load tests/c-mode-incremental-highlighting.mon` — passed.
- `MONAD_CORE=../monadc/core tests/g0/run.sh undo-properties` — passed.
- `make test-rope-edit` and `make test-render-plan` — passed.
- `tests/face-remap.mon` — passed.

The GUI workload reports CPU frame timing; it does not measure Wayland
compositor presentation feedback. Tree-sitter parsing and glyph drawing remain
the largest measured costs in their respective workloads.
