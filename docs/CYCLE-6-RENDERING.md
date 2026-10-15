# Cycle 6: completion regression and validation closure

## Scope

This follow-up closes the two correctness gates left open after Cycle 5. It
does not claim a new renderer speedup: its changes are the Monad primitive
arity bridge, a real GUI regression for broad `C-h v`, the GUI test target,
and the corresponding test and cycle documentation.

## Marginalia regression

The user reported that broad `C-h v` completion showed only variable names.
The current implementation already had the active-read marginalia route, but
the test suite only checked its source structure. `tests/marginalia-ui.sh` now
starts Glemax through XWayland, invokes `C-h v`, opens the broad completion
list, and runs a test-only audit from the actual `*Completions*` window. It
checks the `completion-show-help` row and exact face IDs at the type, null
value, and documentation columns. `make test-gui` runs this regression.

The fresh GUI buffer contains the expected text and all three colored face
spans. This confirms the current source/build path; an already-running editor
process should be restarted after updating the executable.

## Primitive arity boundary

Native primitive failures inside a compiled Monad callback were being
contained at the C callback boundary, where a wrong-arity call became nil
before an enclosing Monad `catch` could observe it. The bridge now preserves
the primitive name and actual/minimum/maximum arity and re-raises
`wrong-number-of-args` inside that catch. The zero-argument `delete-region`
and `kill-region` probes now match Emacs.

## Validation

- `make test` — PASS; 10 differential assertion cases, with the known
  `api-present` and `indexing` survey differences.
- `make asan` — PASS.
- `ASAN_OPTIONS=detect_leaks=0 GLEMAX_BIN=./glemax_asan tests/run.sh api-arity`
  — PASS (11 assertions).
- `make test-gui` — PASS; the frame and wheel tests skip under native Wayland
  because xdotool cannot discover those windows, and the Marginalia regression
  passes through XWayland.
- `git diff --check HEAD` and `git -C ../obsidian diff --check HEAD` — PASS.

An additional ASan GUI launch did not produce the audit marker before its
timeout. The ordinary GUI test and the changed primitive path under ASan/UBSan
both pass; GUI-under-ASan remains unverified.

## Opinion and next work

This is a useful closure cycle: an architectural boundary bug is now covered
by the differential suite, and the Marginalia report is checked at the buffer
and text-property level instead of being inferred from source code. The
current rendering path still needs a measured glyph/vertex emission profile
and compositor presentation timing before further low-level restructuring.
The next cycle should resume renderer work from those profiles and continue
the public Monad embedding ABI cleanup.
