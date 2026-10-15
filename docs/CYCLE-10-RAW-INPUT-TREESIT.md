# Cycle 10: Raw input with Tree-sitter

## Profile

The headless key lifecycle loaded `lisp/dired.mon` (49,062 characters), enabled
`monad-mode`, then dispatched 20 `a`/`<backspace>` pairs through
`keychord-process-key`. Before this change, every edit parsed and highlighted
immediately: 42 parser calls used 242.1 ms in `ts_parser_parse`, and 42
highlight-range calls used 82.4 ms. The native command bodies spent 312.8 ms
across 40 events.

Tree-sitter edits now update the edited old tree and accumulate an edited
snapshot plus a conservative union of dirty byte ranges. Parsing and incremental
highlighting are flushed when the buffer is drawn, when a Tree-sitter query
needs a current tree, or when `face-id-at-position` needs current syntax faces.
The input loop already drains queued events before rendering, so a burst of
input is parsed once before its next visible frame instead of once per key.

For the same 40-event batch followed by a forced tree query, the trace recorded
3 parser calls (24.9 ms total) and 3 highlight-range calls (6.1 ms total; the
remaining calls include mode setup). Command-body time fell to 2.7 ms total,
about 99% lower. This measures work before one final query/flush; it is not a
claim that one isolated key no longer waits for its next frame's parse.

## Verification

- `make -j` — passed.
- `make test-rope-edit test-trace-json` — passed.
- `tests/c-mode-incremental-highlighting.mon` — passed, including multiple pending edits at separated positions and parity against full highlighting.
- `tests/treesit-delimiter-depth.mon` — passed at 140 nested levels.
- `sh tests/keychord-hotpath.sh`, `sh tests/keychord-repeat-hotpath.sh`, and `sh tests/keychord-embedding-hotpath.sh` — passed.
- `tests/run.sh undo-properties undo-utf8 markers` — passed: 8 cases, 0 failures.

The profile uses the real before-command / command / after-command key lifecycle
in batch mode. Frame-time flushing is wired through `draw_buffer`. The GUI smoke
test could not run here: `xdpyinfo` reports no reachable X11 server, and GLFW
failed to initialize during the initial attempt.
