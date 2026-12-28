# Cycle 3: measured renderer and completion hot paths

> **Measurement correction (Cycle 4):** the render table and
> `docs/perf/cycle3-final.json` in this report are invalid. Those benchmark
> scenarios called an unbound `erase-buffer`; the previous runner treated the
> resulting empty-buffer process exit as a successful sample. Do not use the
> Cycle 3 measurements as evidence. Cycle 4 fixes scenario readiness checks
> and records a valid before/after run in `docs/CYCLE-4-RENDERING.md` and
> `docs/perf/cycle4-valid-{before,after}.json`.

## Work completed

The renderer benchmark lifecycle now exits through normal editor cleanup after
the requested measurement interval. The former benchmark timer could starve
under an uncapped render loop, leaving the runner to time out. Benchmark runs
use `GLEMAX_BENCH_SECONDS`; the normal interactive loop remains uncapped unless
`GLEMAX_MAX_FPS` is explicitly set.

`RenderFaceRun` now stores only a run start and face ID. Its end is the next
run's start, or the plan's range end. This reduces the hot face-run record from
24 bytes to 16 bytes on the target ABI and avoids storing derivable data.
The cached plan retains the same invalidation keys and lookup behavior.

Obsidian's ordinary glyph path no longer copies shader and event metadata to
all six vertices when the glyph uses shader 0 and has no edit event. Glemax
also avoids preparing that metadata for ordinary glyphs. Face shaders and
insertion/deletion events retain their payload path. A focused C regression
test covers the fast-path predicate.

The `C-h v` path had a separate algorithmic bottleneck. Candidate insertion
performed a linear duplicate search for every name, and the documentation scan
queried live language objects for every entry, including function docs. The
profile on this checkout measured the cold scan at 6.2 seconds: about 6.1
seconds were in documentation eligibility checks, while sort and list building
took under 0.2 ms. The builder now appends names and sorts/uniques once, and
uses the indexed function-name tables to skip function documentation entries.
Variable docs come directly from the documentation index; default and local
variables still use the bound-variable checks. The same profile measured a
cold build at 64.8 ms and warm reads at 2–4 microseconds. Use
`GLEMAX_PROFILE_VARIABLE_COMPLETION=1` to collect those numbers on another
checkout.

The `*Completions*` view preserves colored marginalia for the initial
unfiltered `C-h v` list as well as narrowed queries. A 128-candidate cutoff had
hidden it precisely for the broad list the user was inspecting. Candidate
collection remains indexed and linearithmic; each candidate gets the same
typed value and documentation styling. The architecture contract rejects
reintroducing a count- or input-dependent suppression gate.

Wrapped visual-line geometry now shares one sorted newline/wrap index. The
cursor visibility cache consults that index at exact wrap boundaries, and
`find_start_position` selects its visible row from the same cache rather than
using a visual row number as a logical line number. This prevents wrapped rows
from being omitted when deciding whether `C-n` has reached the modeline. A
focused C test covers row selection and exact wrap-boundary positions.

Ctrl+wheel changes the buffer's text scale. Ctrl+Meta+wheel changes global
text scale. Both zoom paths no longer call the keyboard zoom helper that
printed transient key instructions in the minibuffer and `*Messages*`. Tests
assert the local/global scope and that neither path writes transient help.
The native wheel automation cannot deliver input in this Wayland session;
`tests/mouse-wheel-scroll.sh` reports the expected platform skip. The forced
X11 probe did not find its test window, so the key-to-action mapping and
no-transient behavior are covered in code/tests, while physical wheel delivery
still needs a live GUI check.

The full integration run also exposed an interactive procedure lifetime bug:
setting `current-interactive-proc` passed a borrowed procedure into an API that
consumes owned values, then dispatch released the same reference again. A
subsequent `C-j` could crash while unlinking the freed closure. The setter now
retains the value before transferring it, and dispatch cleanup resets the
interactive binding on both normal and thrown exits. The scratch regression
now checks that a failed interactive evaluation leaves no active command.
It also exposed a skipped help module: `C-h d` referenced a command binding
before the batch module loader registered it. `lisp/help.mon` now binds the key
to a small interactive wrapper that resolves the native command when called,
and the explicit module inventory and behavior fixture include the help module.

The same integration run exposed two Dired test issues. Its fixture used
`getenv("PWD")`, which is nil in this batch runtime, and Dired reused a listing
by short buffer name even when the requested directory differed. The fixture
now derives absolute paths with `expand-file-name`, and the Dired buffer picker
uses a path-qualified name when a different directory collides. `dired-jump`
now uses the startup directory for an unnamed scratch buffer and passes for
both the scratch buffer and a visited file. Its selected path is bound before
calling `dired`; passing the conditional expression inline did not switch
buffers. `string-join` now preserves input order instead of reversing each
joined sequence. Dired uses that contract with `string-split` to quote
apostrophes safely; the reversed join corrupted directory listings and
filenames containing apostrophes. Info's URL and search builders now reverse
their intentionally reverse-built lists at the callsites that need source
order. Dired's copy/move destination helper also binds the directory, basename,
and final path separately; its inline expression returned nil for a directory
destination. Hide-details now toggles a buffer-local flag and applies/removes
invisibility over existing listing rows without moving point; directory
headings are excluded from row parsing.

## Measurements

The saved before/after run used the six real-GUI scenarios in
`tests/render/scenarios/`: plain text, dense face changes, multiple properties,
mixed boxed faces, continuous scrolling, and continuous edits. In the recorded
comparison, `draw_buffer` median self-time changed as follows:

| Scenario | Before | After | Change |
| --- | ---: | ---: | ---: |
| plain | 20.09 µs | 15.18 µs | -24.5% |
| dense faces | 17.74 µs | 15.67 µs | -11.6% |
| multiple properties | 16.95 µs | 15.17 µs | -10.5% |
| boxed mixed | 16.69 µs | 14.87 µs | -10.9% |
| dense scroll | 15.49 µs | 15.81 µs | +2.1% |
| dense edit | 15.58 µs | 15.23 µs | -2.3% |

These are measurements from one machine and short runs; the baseline was a
single repeat, so small changes are within likely run-to-run noise. The
scrolling case did not improve and should be the first target for the next
redisplay cycle. A fresh two-repeat Wayland desktop run is captured at
`docs/perf/cycle3-final.json`. Its scenario p50s ranged from 0.436 to
0.473 ms, p95s from 0.938 to 1.076 ms, and median CPU-loop throughput from
2,112 to 2,297 frames/s. The p99s were 3.59–4.04 ms, with occasional 29–32 ms
outliers. These are CPU frame-loop timestamps; the harness does not collect
Wayland presentation feedback, so they do not establish the displayed refresh
rate or explain a 50 FPS compositor result. Build output is excluded from the
source handoff.

## Emacs and engine research

The relevant local Emacs implementation keeps current and desired glyph
matrices, reuses unchanged rows, and only updates rows that need redisplay.
That is a strong direction for a later Glemax visible-row cache. The current
RenderPlan caches face-run topology, but it does not yet retain a compact
resolved glyph-row list. Avoid copying Emacs's full matrix machinery until
Glemax has measured damage ranges and row reuse.

Obsidian currently submits expanded per-vertex data and uploads the active
vertex range. Removing inert face payload copies is a safe local improvement.
The larger opportunity is a compact glyph instance stream or retained row
submission, but it needs a painter-order, clipping, and partial-upload design
before implementation. The source is not ready for a broad renderer rewrite.

## Validation and installation

Focused render scheduler, RenderPlan, face-data fast-path, trace JSON, source
architecture contracts, variable-description cache, wrap-index, scoped
text-scale, face-shader API, frame-keybindings, help-module inventory, Dired
path behavior, and scratch interactive-dispatch checks pass. `make test` now
reaches the differential suite: nine cases pass, the `api-present` and
`indexing` surveys report expected differences, and `api-arity` fails because
zero-argument calls to `delete-region` and `kill-region` are accepted by the
Monad image. The mismatch is in runtime arity-error propagation, not the
two-argument command path. The separate `wrapped-window-scroll.mon` script
still crashes under batch and is not counted as proof of interactive `C-n`
behavior. The physical wheel automation skips on this Wayland session;
forcing its X11 path did not produce a discoverable test window.

`make asan` builds successfully. The wrap-index C regression, Dired path
fixture, and both variable-description fixtures also pass under
AddressSanitizer/UndefinedBehaviorSanitizer with leak detection disabled for
the process-global runtime image.

The sibling Obsidian `make clean && make install` completed the clean rebuild,
but installing under `/usr` was denied because this session has no sudo
credentials. `make INSTALL_DIR=/home/l/.local install` succeeded. Glemax then
rebuilt against that engine.

## Next cycle

Prioritize row-level damage and retained glyph submission, with steady-state,
scroll, edit, and property-churn measurements on the same Wayland desktop.
Then profile font selection and text scaling separately, and define a bounded
font preload policy based on actual zoom usage rather than embedding every
possible font size.

Add a separate opt-in visual batch runner: it should show each requested batch
operation in a GUI, wait a configurable interval, and advance only after the
frame is presented. Normal `--batch` must remain headless and deterministic.
The existing option parser runs batch instructions in one headless pipeline,
so timed visual execution needs an explicit mode and should not change that
contract implicitly.
