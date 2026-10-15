# Cycle 11: C-w and C-backspace in Tree-sitter buffers

## Profile and optimization

The C-w profile selected 1,000 characters in Tree-sitter-backed
`lisp/dired.mon` and dispatched the real key lifecycle. Before this change,
deletion animation capture resolved the effective face independently for each
of its 512 saved glyphs. `textprop_face_remap_lookup` accounted for 1.24 ms
across those 512 calls; the kill payload itself took only about 30 μs.

Deletion capture now traverses deleted codepoints with one rope iterator and
resolves effective faces once per face run, filling the animation's face IDs
for the run. It retains the same 512-glyph animation payload and effective
face remappings. A trace scope now separates animation capture from the rest
of the edit.

For the same 1,000-character C-w profile, animation capture fell to 21.3 μs,
and key command time fell from 6.85 ms to 0.46 ms (about 93% lower). Kill
payload construction remained about 30 μs. A long-word C-backspace profile
measured 22.9 μs for animation capture and 30.0 μs for the kill payload.
The Wayland clipboard backend was disabled in these measurements to avoid
changing the user's system clipboard.

`update_window_scroll` remains about 0.5 ms per command in the headless profile;
the deferred Tree-sitter parse/highlight work still occurs once when the dirty
buffer is next queried or drawn.

## Follow-up: repeated kills and large regions

The rope profile found that file loading created a single file-sized leaf.
Chunked UTF-8-aligned bulk construction bounds subsequent key edits to local
leaf movement. A matched raw-input run in `lisp/dired.mon` reduced the rope
insertion scope from 1.364 ms across 23 calls to 8.68 μs across 21 calls.
Repeated deletion events now reuse their event object and glyph arrays instead
of freeing and allocating three objects for each C-backspace/C-w.

For a 49,062-character full-buffer C-w, `buffer_edit_replace` fell from
2.08 ms to 0.66 ms. The prior path edited the entire Tree-sitter tree and
converted the old end position; the optimized path drops the old tree for a
large prefix deletion, avoids those point conversions, and reparses from the
new buffer. Dropping/freeing the tree itself took 0.50 ms in this trace.

A 20-event C-<backspace> run produced 10 word deletions: the measured
`buffer_edit_replace` total was 0.46 ms, deletion-animation capture 49.2 μs,
kill-payload construction 38.2 μs, and rope deletion 2.71 μs. These batch runs
disable Wayland clipboard access and have no rendered frames; they do not
measure the real compositor or visible post-command scroll.

## Verification

- `make -j` — passed.
- `make test-rope-edit test-trace-json` — passed.
- `tests/c-mode-incremental-highlighting.mon` — passed, including multiple pending edits.
- `tests/treesit-delimiter-depth.mon` — passed at 140 nested levels.
- Key lifecycle, held-key repeat, and dynamic-command dispatch tests — passed.
- Undo/property/marker suite — passed: 8 cases, 0 failures.
- `tests/face-shader-api.sh` — passed.
- `tests/gui-treesit-delete.sh` — skipped because the current environment has no reachable X11 server.
