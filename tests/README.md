# Differential test suite

## Suite structure and metadata

Tests are grouped by the boundary they prove, not by implementation file type:

| lane | location / target | contract |
|---|---|---|
| Language compatibility | `cases/` and `tests/run.sh` | Monad programs compared byte-for-byte with `emacs --batch` reference programs |
| Editor behavior | top-level `*.mon`, `make test-monad-source` | Assertions against the live Glemax image; test logic stays in Monad |
| Host integration | `*.sh`, `make test` / `make test-gui` | Process, build, GUI, OS, ABI, and C-only boundaries that a Monad image cannot observe |
| Rendering | `render/` | Scenario inputs plus deterministic runner and image/contract assertions |
| Performance | `bench/` | Measurement and allocator contracts; not correctness substitutes |

The concrete tree follows those boundaries:

| path | contents |
|---|---|
| `ert/{core,reader,elisp}/` | Atomic Elisp ERT fixtures, separated by API, reader, and macro compatibility |
| `cases/markers/` | Paired Monad/Elisp marker behavior cases |
| `g0/`, `cases/` | Focused language and editor behavior regressions |
| `render/`, `bench/` | Dedicated deterministic rendering and performance harnesses |
| top-level `*.mon` | Monad integration entrypoints referenced by `test-monad-source` or a focused shell driver |
| top-level `*.c` and `*.sh` | Native C unit boundaries and OS/process/build/GUI orchestration |

Every new Monad test MUST start with compiler test metadata before executable
forms, as bare top-level `:TEST-KEY value` lines (never wrapped in a form):
`:TEST-ID`, `:TEST-CONTEXT`, `:TEST-PURPOSE`, `:TEST-ATOM`,
`:TEST-EXPECT`, and `:TEST-TIER`. IDs are stable, lower-case, and unique.
`TEST-CONTEXT` names the behavior or upstream test that motivated the case;
`TEST-ATOM` states one externally visible invariant; `TEST-EXPECT` names the
observable pass condition. The compiler's regression metadata vocabulary is
used verbatim so the same fixture remains discoverable by Monad tooling.

GNU Emacs ERT is the behavioral source for compatibility cases. The
[`ERT compatibility skill`](../skills/ert-compatibility/SKILL.md) is the
canonical work procedure, API map, metadata contract, and acceptance checklist.
ERT-origin
tests live in `tests/ert/` as `.el` files and execute under Glemax using the
Monad-hosted `lisp/ert.mon` compatibility layer; test bodies remain Elisp.
Their `:TEST-KEY value` headers are bare top-level Monad metadata, not comments
or parenthesized forms. ERT fixtures also carry `TEST-CATEGORY`, linked to the
parent graph in `tests/ert/categories.toml`; the runner validates and queries
that graph with `--category ID`. `tests/ert/run-native.sh` strips only these
metadata lines into a temporary copy before GNU Emacs loads the unchanged Elisp
bodies.
`tests/ert/run.sh FILE TEST-NAME` selects one named test;
`tests/ert/run.sh --name TEST-NAME` selects it across the suite; omitting the
selector runs all registered tests in the selected file or suite.
`tests/ert/run.sh --list [FILE]` lists selected fixture metadata, and
`tests/ert/run.sh --validate-metadata` checks required top-of-file fields and
unique IDs and category links without running tests.
`tests/ert/run.sh --category ert.core` runs a metadata category and its
descendants. The runner uses the compiler make console
style: timestamped header, selection and execution sections, per-test status,
and a summary. It defaults `MONAD_CORE` to the sibling MonadC checkout and uses
an isolated temporary core cache; explicit environment values override both.
Each selected ERT test runs in a fresh Glemax process, so test registrations,
assertion state, and image-side effects cannot leak between cases.
`--no-color` disables ANSI output; `MONAD_TIMESTAMPS=off|elapsed` controls
timestamps. The current layer
covers registration, `make-ert-test`, `ert-test-boundp`, `ert-get-test`, test
name/body/documentation accessors, exact-symbol and regexp selection
(including an optional test universe), member and test-object selectors,
nested test execution, pass/fail result predicates and condition accessors,
`ert-fail`, `should`, `should-not`, and `should-error` with exact `:type`
matching (including generic `error`) are supported, along with top-level ERT
`:tags`/`:expected-result` options and `ert-test-tags`. Selectors support nil
(empty), t (all), exact symbols, regexps, member/eql, test objects, tags, and
the `and`/`or`/`not` combinators. Predicate selectors (`satisfies`), result
state selectors (`:new`, `:passed`, `:failed`, `:expected`, `:unexpected`),
condition inheritance, skipped result objects, structured results
and listeners, and the broader ERT library remain unsupported. `make-ert-test`
does not yet accept directly constructed `:tags` in compiled Elisp; tags on
`ert-deftest` registrations and tag selection are covered. Elisp `setq`
currently updates image bindings rather than mutable lexical captures, so
tests relying on a closure mutating a lexically bound variable are not yet
compatible. Character literals currently cover ASCII and byte escapes only;
the compiler's `Char` representation is byte-sized, so Unicode character
values require a cross-cutting type/runtime change. ERT fixtures are grouped
under `tests/ert/core/` for ERT APIs, `tests/ert/reader/` for reader syntax, and
`tests/ert/elisp/` for Elisp macro compatibility. Port
each applicable upstream contract as a
separate atomic Elisp test and cite its original ERT test and source in the
metadata/comments. The marker
suite is grouped under `cases/markers/`, with one Monad test per behavior and a
paired Elisp oracle.
`goto-char-copy` adapts `marker-goto-char-from-other-buffer` from
`test/src/marker-tests.el`; other marker cases are parity contracts informed
by that ERT file. `marker-set-window-start-from-other-buffer` and
`marker-set-window-point-from-other-buffer` are not ported: Glemax's window
setters currently accept integer positions, while those ERT cases require
marker-valued positions across buffers. `marker-markers-in` is also excluded
because Glemax does not expose Emacs' `markers-in` primitive. These are
explicit compatibility gaps, not silently skipped tests.

The three-runtime performance matrices are documented in
[bench/README.md](bench/README.md). Run `make bench` for the 14-row Glemax
matrix and seven-row public embedding matrix, ordered Monad/Guile/Emacs, with
checked outputs, strict median gates, and recorded timings. `make test` includes
the Glemax matrix integrity tests, completion allocator test, and
Monad-executed ERT core tests without imposing machine-dependent timing limits.
`make test-ert` runs only the ERT compatibility lane.

## Lisp compatibility census

Run `python3 tools/lisp_compat.py` to recursively inspect every `.mon` module
under `lisp/` and compare it with a same-basename `.el` or `.el.gz` file in
`/usr/local/share/emacs/32.0.50/lisp/emacs-lisp/`. It prints one colored
diagnostic per module on a terminal: `MATCH` (70%+ token/function overlap),
`RELATED` (35–69.9%), `DIVERGED` (below 35%), `NO-PEER` (no filename match), or
`READ-ERROR`. The score ignores comments and string contents and is a source
similarity signal, not proof of semantic compatibility. `--name SUBSTRING`
narrows a recursive run; `--root DIR` and `--emacs-root DIR` select trees;
`--color auto|always|never` controls ANSI colors; `--fail-under PERCENT` makes
missing or below-threshold peers fail. `make test` runs the checker tests and a
non-gating full census. The Emacs reference path is configurable because
installed source layouts differ by version and packaging.

`make test-monad-source` runs 54 checked `.mon` programs through the Glemax
batch runner, covering the runtime surface, variables, closures, predicates,
short-circuit effects, alist boundaries, keymaps, themes, frame commands, timer
identity/deadline behavior, show-paren timer rescheduling, delayed Show Paren
dispatch with Dired active (covering the bridge-recursion regression), Scheme-derived
scratch-mode initialization with C-j evaluation, repository-relative directory
visits, killed-buffer respawn, and programming-mode rainbow-delimiters
activation, C-mode incremental highlighting after completing a C
keyword and comparing incremental face maps with full refreshes across UTF-8,
insert/delete, multiline, and same-shape predicate edits, global Blink Cursor
mode toggle/renderer state, rainbow mode colorization and cleanup, savehist nullable
interval semantics, nested-list motion, message text properties,
*Messages* cursor motion, append-stable history position, forward/backward
page cursor semantics and canonical `window-start` movement while output
arrives, and scroll-boundary stability,
including page-scroll overlap when `next-screen-context-lines` changes,
which-key popup rendering, idle-timer dispatch, and
interactive mode toggling, interactive text-scale arguments and transient-map
cancellation on movement, C-x x t fallthrough, or other non-scale input, buffer-local
face remapping and global face-height
adjustment, Tree-sitter comment-only hl-todo matching/navigation/insertion/occurrences,
buffer-specific `describe-mode` output, keymap binding reports,
shared Help-mode setup and heading navigation,
command/type/documentation Apropos results with actionable function/variable buttons,
no-argument interactive theme loading, native adjacent-line and active-region
transposition, compilation of the shipped multiline C Tree-sitter highlight
query, relative/directory-prefixed filename completion, and recovery from a
wrong-arity interactive command into the `*Backtrace*` buffer. The report
uses `backtrace-mode`, derived from `special-mode`, so it inherits read-only
behavior. `n` and `p` move through the frames, `RET` describes the function,
`s` visits the source, and `q` kills the report buffer and closes its
displayed window when another window is available. Opening a report selects
its displayed window; `tests/backtrace-selection.sh` exercises this in the
native GUI and verifies the key hints are in the header line rather than the
report. `tests/interactive-error.mon` checks report content, the header line
and the history of errors in batch. Compiler source spans are
not yet transferred into the editor report.
Run the focused diagnostic and recovery fixtures with
`./glemax --batch --load tests/interactive-error.mon` and
`./glemax --batch --load tests/scratch-scheme-mode.mon`; `make test-monad-source` runs
the integrated Monad source suite. `sh tests/eval-monad.sh` checks that
`C-x C-e` and `M-:` route values through the editor and preserve sequential
top-level definitions.
`tests/rainbow-mode.mon` verifies that Rainbow Delimiters uses Tree-sitter
captures and renderer faces without overwriting string, keyword, or user face
properties, including after an edit shifts captured delimiters.
`tests/blink-cursor-mode.mon` checks that `M-x blink-cursor-mode` toggles the
native cursor state, and that numeric arguments enable or disable it.
`tests/double-click-paren.mon` exercises the same native click recognizer used
by the GUI, proving that two clicks on (), [], or {} activate the standard
region and move point to the matching delimiter; it also checks strings and
comments are excluded. `tests/mark-command.mon` covers the prefix form of
`C-SPC` mark-ring restoration through the Monad command implementation.
`tests/marker-finalizer.mon` collects discarded marker wrappers and verifies that
live marker positions remain correct through subsequent edits.
`make test-rope-edit` covers in-leaf insert/delete, UTF-8 character boundaries,
newline metrics, and structural edits spanning multiple rope leaves.
Monad/C callback recursion is bounded at 32 bridge crossings; callback errors
return nil at the boundary and use the same diagnostic path. Repeated failures
append reports so an earlier `*Backtrace*` is not discarded. Delayed Show
Paren scanning uses the native editor tick, avoiding an image callback from the
timer dispatcher on every idle cycle.
Scratch evaluation sends the original top-level form to the persistent Monad
REPL and lets its result printer produce output; it does not wrap user forms in
`display`, which would turn a top-level definition into a nested expression.
The regression also submits an unbound name, checks that the compiler
diagnostic is recorded in `*Backtrace*`, and verifies the earlier definition
still evaluates afterward. Interactive command dispatch resolves metadata from
the editor-owned canonical command object rather than constructing and dropping
a fresh procedure wrapper from the live image.
`tests/dired-jump.mon` verifies that `C-x C-j` opens the startup working
directory from scratch and the visited file's containing directory from a file
buffer. Its integration regression then presses Dired's `q`, verifies that the
visited file buffer is restored, and confirms that the listing remains reusable.
`tests/diredfl.mon` enables Diredfl from the visited-file jump path and checks
the effective filename face in the live Dired buffer.
The delayed Show Paren regression repeatedly dispatches its idle callback in
Dired through the native editor tick and checks that no timer callback enters
`*Backtrace*`.
The interactive command-surface regression verifies that `M-\\` dispatches
`delete-horizontal-space`.
The frame command regression also exercises the `%F` modeline field after
creating, cycling, and deleting a live frame; `%F` is recomputed from the
frame ring and styled with the selected/inactive modeline face.
The file-completion implementation abbreviates the initial prompt directory
under `$HOME` while retaining an absolute directory for filesystem scans.
`tests/file-completion.mon` also visits a completed directory and requires a
populated Dired listing. `tests/live-markers.mon` verifies that named markers
follow edits, jump to their updated position, and remain isolated to their
source buffer. `test-modeline-drag` checks that line-wise modeline resizing
keeps the split fixed while the pointer is inside the modeline, steps when it
exits the top edge, and steps in the opposite direction only after it exits
the bottom edge.
The repeated `describe-variable` report also checks that its completion cache
builds only once; the two prompt names come from
`tests/describe-variable-cache.input`.
The `describe-function` cache fixture checks that repeated prompts reuse the
same candidate list and that a later image definition invalidates it; prompt
names come from `tests/describe-function-cache.input`.
The documented variable, function, and face Help reports, startup face-shader
assignments, stable shader names, shader-attribute inheritance/overrides, and
the `describe-key` message report are asserted in Monad or the focused
`tests/face-shader-api.sh` integration;
interactive prompt text comes from small `.input` fixtures.
`tests/helpful.el` checks what the Helpful buffers show and visit for Lisp, C
and what has no file, `tests/rx.el` compares `rx` with what Emacs 31 makes of
the same forms, `tests/fields.el` and `tests/emacs-lisp-more.el` are ERT files that pass in Emacs
as well (`emacs -Q --batch -l FILE`), and `tests/startup-image.sh` checks that starting replays the baked
image instead of starting the compiler, in a window as well as with --batch.
`tests/helpful.mon` checks the C-h entry points, the default
heading-navigation map, and completion limited to interactive commands.
`tests/helpful-ui.sh` opens a Helpful report in a real GUI, audits its source
link and `n` heading movement, opens command Apropos results, then follows a
major-mode button from `describe-mode`.
The M-x, file, Dired, and isearch completion inventory is also asserted in
`tests/mx-completion.mon`; process-level prompt rendering remains in the host
integration checks.
The migration parity test checks that Dired movement and action keys plus
`C-x C-j` survived the `.scm` to `.mon` port, and that the original text-mode
`C-c 1` and `C-c 2` bindings remain available.
The all-module integration
driver loads all 43 shipped modules in dependency order, then runs its
behavior assertions from a Monad fixture; the shell layer checks process
status, source inventory, and success markers.

`tests/monad-core-fallback.sh` verifies the default native-only startup path:
Glemax starts a batch image and evaluates a form without importing Monad core
or attempting shipped libraries/user configuration.

Runs each test case under both glemax and GNU Emacs and diffs the
results. Glemax is meant to be bug-compatible with Emacs, so the
reference is `emacs --batch`, not a set of hand-written expectations.

```sh
make test                 # all cases
tests/run.sh point        # one case
tests/run.sh point words  # several
tests/run.sh markers      # every case in the markers subsystem
tests/run.sh markers/copy # one nested atomic case
tests/run.sh markers/copy.mon
```

Selectors accept one case, multiple cases, a nested case path with or without
`.mon`, or a directory selector. With no selectors, discovery is recursive.
Each `.mon` case has an adjacent `.el` oracle and the runner executes that
oracle as Elisp in GNU Emacs; Glemax runs the Monad source. These are separate
language implementations with normalized output, not Elisp execution inside
Glemax.

Requires `emacs` on `PATH` (override with `EMACS_BIN=`). Set
`GLEMAX_BIN=` to test a different build, e.g. the sanitizer build:

```sh
GLEMAX_BIN=./glemax_asan tests/run.sh point
```

## Layout

| path                         | role                                             |
|------------------------------|--------------------------------------------------|
| `run.sh`                     | runner; diffs the two implementations            |
| `gx`                         | quiet one-off expression probe                   |
| `gq`                         | quiet one-off probe, prints only the result line |
| `prelude.mon` / `prelude.el` | reporting + coordinate adapter                   |
| `cases/<name>.mon` / `.el`   | compatibility case, mirrored in both dialects   |
| `cases/<group>/<atom>.mon` / `.el` | atomic compatibility cases, mirrored in both dialects |

## Canonical language case inventory

Each current compatibility case has one canonical Monad source and a matched
Elisp reference. The runner is host infrastructure for process startup,
coordinate adaptation, and exact output comparison; assertions belong in the
Monad case. `api-present` and `indexing` are intentional reports listed in
`report-only.txt`.

| Case | Monad source | Kind |
|---|---|---|
| `api-arity` | `cases/api-arity.mon` | assertion |
| `api-present` | `cases/api-present.mon` | report only |
| `completion` | `cases/completion.mon` | assertion |
| `frames` | `cases/frames.mon` | assertion |
| `indexing` | `cases/indexing.mon` | report only |
| `markers/*` | `cases/markers/*.mon` | atomic assertions |
| `point` | `cases/point.mon` | assertion |
| `prefix-arg` | `cases/prefix-arg.mon` | assertion |
| `smoke` | `cases/smoke.mon` | assertion |
| `undo-properties` | `cases/undo-properties.mon` | assertion |
| `undo-utf8` | `cases/undo-utf8.mon` | assertion |
| `words` | `cases/words.mon` | assertion |

The remaining shell-driven integration tests are catalogued by their actual
boundary: build/link and source policy, ABI/ownership/sanitizer, process
diagnostics and persistence, GUI/window state, or feature behavior. Feature
behavior moves into `.mon` fixtures when the image can observe it; the shell
keeps only setup and host-visible checks. For example,
`tests/transpose-lines.mon` covers adjacent-line movement and active-region
transposition through the live image's dynamically resolved helper.
`tests/text-properties-kill.mon` checks that kill/yank preserves both built-in
face properties and arbitrary user properties. Its assertions now run in the
Monad source lane; the former shell `--eval` wrapper has been removed.
Clipboard ownership after Glemax exits is not part of the editor contract;
killed text remains available through the system clipboard while the editor
owns it.

`tests/mouse-wheel-scroll.c` checks GLFW offset accumulation, including
fractional touchpad offsets and direction changes. `make test-gui` also runs
`tests/mouse-wheel-scroll.sh`, which sends physical X11 wheel events and
compares the canonical viewport start; it skips on native Wayland when the
window cannot be targeted through xdotool.

`tests/mode-line-mouse.sh` clicks the line number in the mode line of a window
that was never resized, and expects column numbers to appear.

These cases are compared with Emacs one by one: `cases/fns` (everyday Elisp
functions), `cases/search` (regular expressions, match data, replacing) and
`cases/editing` (kills, whitespace, lines, case, filling, comments), and `cases/which-key` (the
pages of the which-key popup under each option). The
following check one feature each: `global-set-key.mon`, `temp-buffers.mon`,
`prefix-argument.mon`, `interactive-spec.mon`, `anonymous-commands.mon`,
`wrap-cache-edits.mon` and `treesit-delimiter-edits.mon`.

`make test-gui` runs `tests/mouse-drag-profile.sh` through XWayland on Wayland.
It sends a bounded 120-event drag across a 5,000-line buffer, checks that the
point and active mark form a real region, and reports callback, hover,
selection, hook, and redraw timings plus process PSS and cgroup peak memory.

`make test-gui` runs `tests/marginalia-ui.sh` through XWayland/X11 on Wayland.
It also checks that terminal `SIGINT` exits Glemax through normal GUI cleanup.
It opens broad `C-h v` completion, then checks the visible `*Completions*`
buffer for a candidate row and exact Marginalia type, null-value, and
documentation face spans.
`tests/marginalia-function-ui.sh` independently opens `C-h f` and verifies a
typed function row, its documentation/type face spans, and exclusion of a
variable fixture from the callable candidates.
`tests/vertico-interaction.sh` exercises C-h v filtering, selected-row faces,
previous/next boundaries, first/last navigation while cycling is enabled,
wrapping, C-g cancellation, and local-mode teardown through the live
minibuffer. The renderer's candidate window and final-page clamp are covered
headlessly by `make test-vertico-render`, which runs via `--batch --eval`.
`make test-vertico-directory` headlessly checks that directory deletion and
parent navigation edit the path after the prompt without changing prompt text.
`make test-vertico-unobtrusive` checks that the single-candidate mode restores
the user's configured candidate count when disabled.
`make test-vertico-flat` checks horizontal candidate order and selected-row
face preservation.
`make test-vertico-reverse` checks reversed candidate order and selection-face
identity.
`make test-vertico-grid` checks column-major layout and selected-face
preservation.
`make test-vertico-indexed` checks index labels and selection-face identity.
`make test-vertico-mouse` checks that rendered candidate text carries the
selection index consumed by mouse hit-testing. `tests/vertico-interaction.sh`
covers the surrounding live minibuffer lifecycle; physical mouse clicks are
not yet part of that smoke test.

Theme loading has headless coverage. The theme Monad programs are invoked with
`--batch --eval '(primitive-load "...")'`; `tests/theme-load-path.sh` creates
an isolated `~/.glemax/themes` fixture and verifies that `load-theme` searches
the configured theme path and applies its face values without a display.

`tests/helpful-ui.sh` checks the real callable report's source link and heading
navigation, command Apropos buttons, and `describe-mode` links in the GUI.

Each case prints `name => value` lines between `>>>BEGIN<<<` and
`>>>END<<<`. The runner keeps only those lines; since glemax `--batch`
became hermetic they are pure noise filtering, but they also guard
against anything a future subsystem prints.

## Hermetic batch

`glemax --batch` never opens a GPU device, an X11 connection or a
window, and (like `emacs --batch`, which implies `-q`) it does not load
an init file. `message` goes to stderr, prompts go to stdout and read
one line from stdin (EOF signals `end-of-file`), and any uncaught
Scheme error prints `Error: <key> (<args>)` to stderr and exits 255.
So the suite runs on CI machines without a GPU and without a display,
and a failing case shows its real error instead of swallowing it.

## Two dialect differences the harness absorbs

**Printing.** `#t` vs `t`, `#\a` vs `?a`, and the symbol `nil` (which is
falsey in Elisp) would all show up as differences. `norm` in the
preludes flattens all of them.

**Index base.** Glemax positions are 0-based, Emacs positions are
1-based. Rather than let that mask every behavioural comparison, each
prelude exposes a coordinate adapter — `ep`, `emin`, `emax`, `elb`,
`ele`, `emk`, `goto-ec`, `set-mark-ec` — which is `+1` on the glemax
side and the identity on the Emacs side. Cases speak only in those. The
index base itself is asserted in `cases/indexing.mon`.

## Reports vs assertions

Most cases are **assertions**: glemax must match Emacs byte for byte,
and any difference fails `make test`. That is where new cases belong.

Two cases are **surveys** — they report a difference rather than
asserting it, so they can never pass and are listed in
`report-only.txt`:

| case          | reports                  |
|---------------|--------------------------|
| `api-present` | which builtins are bound |
| `indexing`    | 0- vs 1-based positions  |

A survey's diff is still printed, just not counted as a failure. If one
starts matching, the runner reports `XPASS` and asks for the entry to be
removed, so the list cannot quietly outlive its purpose.

The assertion cases are regression contracts: new compatibility work should
make them stay green.  The two surveys in `report-only.txt` remain deliberate
cross-implementation reports rather than pass/fail gates.

The headless `frame-config-hotpath.sh` probe exercises the same scalar refresh
used by GUI frames after startup.  Its steady-state reflection count must be
zero: compiler-owned scalar cells are resolved once, and missing/legacy
variables are served by the host cache.

`keychord-hotpath.sh` additionally requires the ordinary typing path to hit
the window cursor/viewport caches, skip show-paren work when no delimiter is
near point, update goal-column state without rebuilding the buffer-local
image alist, read prefix arguments from the host mirror, update the newline
index incrementally, reuse shader events and pooled undo records, and hit the
generation-validated keymap lookup cache.  These caches
invalidate conservatively for layout changes, unrelated edits, mode changes,
and explicit Lisp writes.

`keychord-embedding-hotpath.sh` repeatedly dispatches a retained Monad closure,
including after an explicit collection, and verifies that the command-loop's
`current-interactive-proc` state uses the cached binding after startup.

`keychord-repeat-hotpath.sh` models one physical press followed by repeated
`GLFW_REPEAT` events and requires the generation-validated repeat binding cache
to handle the held-key path without re-resolving the layered keymap.

`timer-repeat-deadline.mon` verifies that repeating timers advance their
deadlines without rewriting the idle timer list.  `gui-frame-pacing.sh`
checks the event-aware wait boundary and deadline-based frame pacing used by
the native loop.  `modeline-hotpath.sh` protects the zero-retain list-walk
contract, while `vulkan-validation-policy.sh` prevents validation middleware
from silently becoming part of normal frame timing.

## Cases

| case              | what it covers                                                            |
|-------------------|---------------------------------------------------------------------------|
| `smoke`           | harness self-check; must stay green                                       |
| `point`           | point arithmetic, line queries, insert/delete-region, mark, empty buffers |
| `words`           | word/sexp/paragraph motion, word case commands, transpose                 |
| `prefix-arg`      | the universal-argument consumption contract                               |
| `api-arity`       | builtin signatures (probe at 0 and 2 args)                                |
| `undo-utf8`       | Unicode insert/delete undo; character-vs-byte coordinate regression       |
| `undo-properties` | deleted text-property snapshots, including property-free gaps             |
| `markers/*`       | marker insertion affinity, deletion collapse, copy, buffer death, and copied-marker navigation |
| `completion`      | exact/common prefixes, predicates, alists, programmed completion, UTF-8 boundaries and ASCII case folding |
| `api-present`     | which builtins are bound at all (survey)                                  |
| `indexing`        | 0- vs 1-based positions (survey)                                          |

The Elisp `.el` files are reference programs run by GNU Emacs. They are not
currently evaluated by Glemax: the live image runs Monad `.mon` source, and
the Elisp-compatible surface is a partial macro/API layer rather than a full
implementation of `ert.el`. In particular, running the installed ERT library
inside the embedded Monad image remains unsupported; no ERT feature is claimed
to work there merely because its Emacs oracle passes.

## Notes for anyone extending this

- `reset!` clears `prefix-arg` as well as the buffer so every assertion starts
  outside a command-loop prefix context.  C commands map that nil state to
  numeric default `1` only while they execute.
- Anything that reads stdin blocks under `--batch`. `goto-char` with no
  argument falls through to `read-from-minibuffer`, so it is excluded
  from the arity probe; the runner also redirects stdin from `/dev/null`.
- Probe commands against a **non-empty** buffer. `forward-char`,
  `kill-line` and `yank` signal for reasons unrelated to arity when the
  buffer is empty, which shows up as a phantom arity difference.
- Guard operations Emacs is allowed to signal on with `attempt`, or the
  Emacs run aborts and every later assertion goes unreported.
- The `name =>` labels in a `.mon`/`.el` pair must match **exactly** —
  the diff is positional, so a mismatched label turns a real result into
  a phantom difference. Same for the number of assertions each file
  emits; if one side aborts early the tail of the diff is all noise.
- Prefer a dialect's own spelling for a shared operation and give it the
  same label: `(quotient 20 6)` / `(truncate (/ 20 6))` both yield `3`
  and belong under `int-div`. Note that Elisp's `%` is `mod`, not
  `quotient` — `(% 20 6)` is `2`, not `3`.
- Some functions are `defsubst`s and read as void at `-Q` even though
  they are standard: in this Emacs both `char-to-int` and
  `integer-to-char` do. Assert on chars rather than on their codes.
- Both `scm` files must be edited, not just one. `sed`-generating a
  mirror is tempting and wrong — it silently carried a `buffer-substring 0`
  into Emacs-only files twice, where `0` is an invalid 1-based position
  and aborts the run.
- `--batch` is intentionally renderer-free and does not initialize Vulkan or
  a display connection. The marker-based `extract()` in `run.sh` remains a
  useful isolation boundary for diagnostics printed by future subsystems.

# Findings

Ordered by severity. All are reproducible with the cases above.

## Closed regression contracts

The suite now pins several bugs that previously lived only in prose:

- **Prefix arguments.** Direct Lisp calls temporarily supply their numeric
  argument to C command implementations and restore the previous command-loop
  state afterwards. `prefix-arg` is nil between commands, and plain `insert`
  never interprets it; repetition belongs to `self-insert-command`.
- **Region API.** `delete-region` and `kill-region` take explicit `(BEG END)`
  arguments and use interactive spec `r`, so Lisp and interactive invocation
  share one implementation instead of exposing incompatible APIs.
- **Character motion.** `forward-char`/`backward-char` still move as far as
  possible, but programmatic out-of-range calls signal `args-out-of-range`
  after reaching the boundary, matching the observable Emacs contract.
- **Word boundaries.** Word motion tracks the boundary before trailing
  punctuation instead of treating a consumed delimiter at end-of-buffer as
  part of the final word.
- **Variable documentation.** `set-var-doc!` records documentation on the
  variable symbol, not on its current value, so `describe-variable` shows the
  documented option instead of the missing-documentation fallback.
- **Show Paren.** `show-paren-function` highlights the nearby delimiter and
  its matching delimiter, including nested pairs, without destroying existing
  text properties.

These behaviors are covered by `prefix-arg`, `api-arity`, `point`, and
`words`; regressions should be fixed in the implementation rather than moved
into `report-only.txt`.

## Remaining: buffer positions are 0-based

**`tests/cases/indexing.mon` — 8 assertions, 6 differ.**

`point-min` is `0` in glemax and `1` in Emacs, and every position is
offset by one.

Worth calling out because it is invisible in casual testing but breaks
ported code silently: the Emacs manual's `(= (point) 1)` idiom for "at
the beginning" is wrong under glemax, and any position crossing the
C/Scheme boundary needs converting. The README describes the predicate
renames (`bobp` → `bob?`) but not the index base.

**This is a design decision, not a bug** — 0-based suits the rope
offsets. But it does bound the README's "100% behavioral compatibility"
claim, and it is worth stating explicitly rather than leaving to be
discovered.

## Remaining: names that differ or are missing

`tests/cases/api-present.mon` probes 82 names. `search-forward`,
`re-search-forward`, `yank-pop`, `sort-lines`, `fill-paragraph`,
`upcase-region`, `join-line`, `rename-buffer` and the rest of the editing
commands in `src/editing.c` and `src/search.c` exist now. Not implemented:
`forward-word-strictly`, `backward-word-strictly`, `indent-region` and
`indent-for-tab-command`; and, outside that probe, narrowing, keyboard macros,
registers, bookmarks and `occur`.

## Harness notes, in case they look like glemax bugs

- `(newline)` is a no-op in glemax under `--batch`; the prelude writes
  `"\n"` explicitly.
- glemax aborts the whole `--batch` run on an uncaught Scheme error, and
  buffered stdout is lost with it. The prelude calls `force-output` after
  every assertion so a late failure still shows the earlier passes.
- glemax rejects `set!` with "Use setq, not set!".
- `princ` is not bound; use `display`.
- `prin1` style output (`%S`) writes a newline inside a string as `\n`; Emacs
  writes it raw.
- `load` needs an absolute path.

## Monad frame bindings

`tests/frame-keybindings-monad.mon` is the regression contract for the native
`C-x 5` prefix. The checked Monad program verifies the frame bindings, creates
and cycles frames, then deletes the selected frame without an explicit frame
argument. The C bootstrap and `init.mon` must install these commands without
relying on the former `lisp/frames.mon` library. `make test-monad-source` also
runs Monad assertions for closure storage in the keymap, C-x 2 dispatch,
physical-key self insert, and theme application. The M-x diagnostic check
stays in a shell test because it inspects a process output stream.

Debugger regression coverage: `debugger-report.c` checks compact UTF-8 formatting
and character-coordinate spans; `buttons.mon` checks overlays, actions and hover;
`backtrace-source.mon` checks real definition navigation; `diagnostic-contract.mon`
checks compiler syntax locations, complete output and RET source navigation;
`special-mode-quit.mon` checks q in sole/split windows, Help and Dired. The image
C test repeats compiled language errors 40 times and verifies evaluator recovery.
Obsidian's `make test-font-unicode` checks real fallback glyphs without Vulkan.

## Dired icons, dynamic expansion and the interpreter

`tests/remove-text-properties.mon` checks that removing a property changes exactly the given range.

`tests/dired-auto-revert.mon` checks that Dired follows changes on disk while point and marks
stay, and that saving creates directories only when asked to. `tests/ewm.mon` checks windows,
monocle mode and workspaces.

`tests/dired-icons.mon` checks the icons of files and directories, `dired-omit-mode` and the
free space in the heading. `tests/dabbrev-cycle.mon` presses `M-/` past the last expansion.
`tests/interpret.sh` compares interpreted with compiled code, and checks that mistakes and
common expressions do not start the compiler, which takes seconds.

`tests/emacs.sh` runs the files of `tests/emacs/` and compares what they print with what
Emacs has printed (`NAME.out`; `tests/emacs.sh --record` makes these again, and needs
`emacs`). `profiler-api.mon` checks the modes of the profiler and who allocated;
`overlays.mon` and `kill-buffer-previous.mon` are what their names say.
