# Cycle 9: Buffer edit path

## Profile and change

The baseline workload inserted and deleted one ASCII character 100 times in a
49,062-character plain buffer. Each edit computed byte offsets before applying
the change; character deletion then converted those same character positions
to byte offsets again inside `rope_delete_chars`.

The edit path now skips byte-offset conversion for plain insertions, computes
the end offset only when deleting characters, and passes the already-computed
byte range into `rope_delete_chars_by_bytes`. The latter keeps the existing
in-leaf fast path and split/concat fallback; `rope_delete_chars` now shares the
same implementation. Undo capture, text-property preservation, marker updates,
and Tree-sitter edit ranges still use the same validated range.

| Scope | Before | After |
| --- | ---: | ---: |
| `buffer_edit_replace` inclusive, 201 operations | 11.18 ms | 6.97 ms |
| Rope deletion, 100 deletes | 2.11 ms | 0.051 ms |
| Byte-offset conversion, 201 edits | 4.06 ms | 2.36 ms across 100 deletes |

This workload reduced inclusive edit-path time by about 38%; rope deletion
scope time fell about 98%. The remaining per-delete conversion is needed for
undo capture and Tree-sitter byte ranges when those features require it.

An 8 KiB insert/delete profile exercised the large-edit path, but its batch
runtime was dominated by interpreter/preload work (272.6 s in
`preload_lisp`), so it is not used as an end-to-end latency claim.

## Follow-up: bounded rope leaves

The large-buffer raw-input profile exposed another rope issue: bulk-loaded
files were stored in one leaf, so ordinary edits used the leaf's spare capacity
and shifted the rest of the file with `memmove`. Bulk creation and large
inserts now split at UTF-8 boundaries into `ROPE_NODE_SIZE` chunks. Leaves can
still use local slack for nearby edits, but a file-sized leaf is no longer the
common representation. Rope traversal stacks also use inline storage and grow
dynamically only when needed, removing the per-copy stack allocation without
restoring the old fixed-depth limit.

For 20 `a`/Backspace pairs in Tree-sitter-backed `lisp/dired.mon`, the measured
`edit_rope_insert` scope fell from 1.364 ms across 23 calls to 8.68 μs across
21 calls. A separate stress assertion bounds the observed tree depth after
8,192 appends; Unicode boundary, bulk insertion, and cross-leaf deletion
checks cover the chunked paths.

## Verification

- `make -j` — passed.
- `make test-rope-edit` — passed, including UTF-8 chunk boundaries, bulk inserts, tree-depth stress, byte-range deletions, and a range spanning rope leaves.
- `make test-trace-json` — passed.
- `tests/run.sh undo-properties undo-utf8 markers` — passed: 8 cases, 0 failures.
- `tests/c-mode-incremental-highlighting.mon` — passed.
- `tests/treesit-delimiter-depth.mon` — passed at 140 nested levels.
