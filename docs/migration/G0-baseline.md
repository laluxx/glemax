# G0 working baseline ledger

This is the working ledger for `M.org` task `m-g0-golden`. The captured source
is the exact Glemax working tree at the time of the G0 snapshot, including its
existing migration changes. It is the comparison point for subsequent work;
it is not a clean Git checkout from before those changes.

## Source and executable snapshot

- Repository revision: `c752f513ffded4278a6b02ca94b2197e475cca15`
- Working tree at capture: 346 tracked paths changed and 72 untracked paths.
- Frozen source archive: [`g0-working-snapshot.tar.zst`](g0-working-snapshot.tar.zst)
  (SHA-256 `747b8feed0ccd0a3fda16ff12d156711c01f80992a909f70833319186f0764e2`).
- Per-file source manifest: [`g0-working-snapshot.sha256`](g0-working-snapshot.sha256)
  (423 files; SHA-256 `3f1c3073be7c698f10a675582162a562352cd014c692db7ef5b82d7c91d247ce`).
- External project header manifest: [`g0-build-headers.sha256`](g0-build-headers.sha256)
  (32 included Obsidian/MonadC headers; SHA-256 `412d731cba8fef4a6244550d0019a1ab738c8653a1e98af55f4aa5996890cc21`).
- Clean Glemax build output: `/tmp/glemax-g0-working-snapshot-20261009/glemax`.
- Build output SHA-256 on two clean builds at that same path:
  `45e7a86c8889f4ef7d472dc174ee42cf7da110b1f5f5811c130104898bfe983a`.
- `--version` prints `glemax 0.1`. A batch evaluation is not yet functional;
  the compiler/core mismatch is recorded below.
- Reproduce by extracting the archive to the same absolute path, then running:
  `make -C /tmp/glemax-g0-working-snapshot-20261009 -j2 ENGINE_DIR=/home/l/xos/projects/c/obsidian MONADC_ROOT=/home/l/xos/projects/c/monadc glemax`.
  The build uses GCC 16.2.1, C23, `-g -Ofast`, and `-D_DEFAULT_SOURCE`.

The successful rebuilds compiled the Glemax sources from an empty build
directory and linked the dependency artifacts below. This pins the actual
inputs more closely than the checkout's up-to-date binary, but the external
dependency source trees are dirty, so reproducing the link requires matching
their recorded outputs.

| Dependency input | Revision | Artifact SHA-256 |
| --- | --- | --- |
| Obsidian `libobsidian.so` | `e022865d2a29c8d38c4acb56a1feee031e940e29` (dirty) | `390e98253625f0dfdb51ae08352046796406b9462ee5da24a52094da5b7133d8` |
| MonadC `dep.o` | `a02be0cda2eb066b7ba7a28071a14906abea89c5` (dirty) | `dbb0fd30da04948256c42cb75480681bab9d1e29482d6e72fd7b3fd3d1d4118d` |
| MonadC `libmonad-compiler.a` | same | `6f967a138b969a09b6560223835e025babc1f0331257c181d5a081d3a393f300` |
| MonadC `libmonad-embed.a` | same | `90843803f288b61318de0eeccde9c7153348e33ad9542a4fe56cadacc9a200e6` |
| MonadC `libmonad-live.a` | same | `35069c118d3f83eb8905bd394672293a8b183a41cd7fb66757f3d32af6709705` |
| MonadC `libmonad.a` | same | `bfcc96251459e5c7cda9b124dc7aa4dc7e8a5797583c9e77515fe8fa2fd87177` |

## C registration census

Generator: [`tools/g0_census.py`](../../tools/g0_census.py)

Generated inventory: [`g0-registrations.tsv`](g0-registrations.tsv)

Regenerate with `python3 tools/g0_census.py`. The generated file currently has
586 registration sites:

| Registration family | Sites |
| --- | ---: |
| Lisp primitive registrations | 395 |
| Interactive command registrations | 86 |
| Native command publications | 14 |
| Native key actions | 74 |
| Callback registrations | 17 |

The TSV records both the registration translation unit and the handler owner
translation unit. All 586 handler owners resolve, including wrappers emitted
by `DEFINE_*` macros. `REGISTER_NATIVE_COMMAND` is recorded as both an
interactive command and a native publication because its macro performs both
registrations. Callback scanning covers named editor and platform callback
registration APIs in `src/**/*.c`; this source-pattern inventory still needs
a manual review for registration mechanisms that use different APIs.

TSV SHA-256 after resolving same-name cross-translation-unit handlers:
`4e500a4410a8f65f9d73941fdc7ff67cfacdeff9068e3ca3966b6a9e325b9172`.
The registration translation unit wins when it contains the referenced C
function, which matches C's local name binding for `lisp_load`.

## Initial source-to-target crosswalk

[`g0-source-target.tsv`](g0-source-target.tsv) groups the 586 registered
items by their 18 current handler-owner translation units and links each file
to candidate M.org task IDs and those tasks' declared dependencies. This is a
planning index only: the tasks overlap by design, and the high-density
`src/lisp.c` row still needs per-symbol caller, semantic-owner and deletion
analysis. The generated [`g0-registration-target.tsv`](g0-registration-target.tsv)
expands the index back to all 586 registration sites, with each exposed name,
handler, owner TU, candidate task and prerequisite visible on its own row. Its
SHA-256 is `e26be2c2007b43c8a938438441c46ad849f5b4913028382a5d898592bf03a6cf`;
regenerate it with `python3 tools/g0_target_map.py`. Every maintainer remains
`UNASSIGNED`; the map does not infer ownership from commit authors. Symbol-level
caller and semantic-owner review, named maintainers and explicit deletion gates
are still required before this completion item can be checked.

## Known test failures observed earlier in this work

- `make test-monad-source` stopped at `tests/modeline-format-visible.mon` with
  a segmentation fault before reaching later source tests.
- The `describe-key-briefly` batch attempt failed while compiling the installed
  Monad prelude `Data/Bool.mon`, reporting a non-exhaustive pattern for `Bool`
  (missing `True`).
- Rebuilt G0 executable: `tests/run.sh api-arity point words markers
  undo-properties undo-utf8 indexing` failed before Monad fixture assertions;
  every Glemax run emitted the same installed-core `Data/Bool.mon` error.
- Setting `MONAD_CORE` to the current MonadC checkout changes the failure to
  `Data/Sequence/Producer.mon: unknown ADT constructor 'Skip'`. Setting it to
  MonadC's local installed core reproduces the `Data/Bool.mon` error. A fresh
  `MONAD_CORE_CACHE` does not change the `Skip` failure, so this is not just a
  stale module cache.
- MonadC compiler artifacts later changed during the session; a separately
  rebuilt Glemax probe now reaches `Data/Sequence/Producer.mon` and reports
  unknown constructor `Observed`. In a temporary core copy, converting the
  `Observation` data declaration to one line moved compilation further, where
  `filter-step` then failed with unbound variable `predicate`. This diagnostic
  copy was kept under `/tmp` and was not used for G0 results.
- A clean build of Git `HEAD` alone is incompatible with the current dirty
  Obsidian headers (`ACTION_SCHEME_PROC` has been replaced by
  `ACTION_MONAD_PROC`). The frozen working-tree archive is therefore the
  buildable source reference for this G0 snapshot.
- On 2026-10-09, the MonadC checkout changed again: `core/prelude/Data/Bool.mon`,
  `src/codegen.c`, `src/main.c`, and `local/bin/monad` are modified, while the
  root `libmonad-compiler.a`, `libmonad-live.a`, and `monad` artifacts used by
  the earlier diagnostic builds are absent. The checked-in `local/bin/monad`
  is dated 05:42 UTC. This later checkout state cannot reproduce the prior
  diagnostic pairing, so it is not evidence of a fixed Glemax runtime. Keep
  the frozen G0 build and the subsequent moving-dependency probes as separate
  records; recapture dependency artifacts before retrying the behavior suite.
- A forced rebuild of Obsidian's shared library failed in its Jolt CMake
  FetchContent step because the local Jolt source was unavailable. The
  existing `libobsidian.so` remained unchanged and is the artifact whose hash
  is recorded above.

These failures are recorded as observations from the current environment, not
as accepted golden behavior. They must be rerun and isolated from the baseline
fixture suite.

## Current dependency diagnostic and first Monad fixture

On 2026-10-09, a fresh Glemax build from the frozen source archive was linked
against the then-current MonadC build artifacts and Obsidian library. The
MonadC artifacts were under `/home/l/xos/projects/c/monadc/build/`; their
`dep.o`, compiler, embed, live, and runtime hashes are recorded in the session
ledger. The resulting diagnostic executable was
`/tmp/glemax-g0-current-deps-20261009b/glemax` (SHA-256
`2b079673f252b0628b4e4f04cd9f135e49756208edb137f0125e2f0708a8e70a`). This
was an initial diagnostic pairing. The later packaged build below supersedes
it for reference captures and replay.

The first frozen Glemax reference capture is
[`fixtures/g0-point-c-reference.tsv`](fixtures/g0-point-c-reference.tsv),
SHA-256 `6a1f359b7d8e35d2f7b749e6c6ce29f9232e70c0bef7bf7fbc18b34c74ac4d0f`.
The 52 captured values come from running the archived Glemax point case; the
test setup and assertions are Monad source. The complete executable assertions
are in [`tests/g0/point.mon`](../../tests/g0/point.mon) (SHA-256
`764dc2ba788b91d760322cf508efc9eeaadf1277e64f02e78d71c812fa433d65`). The
runner is [`tests/g0/run.sh`](../../tests/g0/run.sh) (SHA-256
`6764542ecdb09827c60bf1cad70d7002e2e6a295a1914bbf15d49811f5fa11fd`); it
checks process status and the fixture completion marker. All 52 captured cases
are asserted, covering movement, line boundaries, insertion, deletion, marks,
empty buffers and trailing newlines. Additional assertions pin native
positions to the user's chosen zero-based API boundary. The fixture passes
with exit status 0 and prints
`ok: G0 point, line, edit, mark, and boundary behavior matches captured C data`.
Run it with:

```sh
LD_LIBRARY_PATH=/tmp/glemax-g0-runtime-repro-verified-20261009/lib \
GLEMAX_BIN=/tmp/glemax-g0-runtime-repro-verified-20261009/glemax \
MONAD_CORE=/tmp/glemax-g0-runtime-repro-verified-20261009/core \
tests/g0/run.sh
```

The test asserts that native `point`, `point-min`, and `point-max` are
zero-based (`0`, `0`, and buffer size respectively), while the Emacs-facing
helpers `ep`, `emin`, and `emax` expose the deliberate `+1` mapping. This is
the chosen API boundary, not an accidental normalization. The runner exits
successfully, but startup still emits a `defun` arity diagnostic and skips
`lisp/rainbow-mode.mon` after an unbound `rainbow-mode--refresh-region`
diagnostic. Record this as an observed startup failure; this point fixture
does not certify whole-startup health or the remaining G0 behavior families.

### Rebuilt current dependency pairing

To make the fixture reference and build result agree on one dependency
pairing, the frozen source archive was extracted to
`/tmp/glemax-g0-current-pairing-20261009a`, then rebuilt successfully with:

```sh
tar --zstd -xf docs/migration/g0-working-snapshot.tar.zst \
  -C /tmp/glemax-g0-current-pairing-20261009a
make -C /tmp/glemax-g0-current-pairing-20261009a -j16 \
  ENGINE_DIR=/home/l/xos/projects/c/obsidian \
  MONADC_ROOT=/home/l/xos/projects/c/monadc glemax
```

The binary SHA-256 is `7f408a4b528039f39b30c9909d47294efab3b0784652bb0af0950a93d1b9e6f8`;
`--version` prints `glemax 0.1`. The successful link used these current
dependency artifacts:

| Build input | SHA-256 |
| --- | --- |
| MonadC `build/obj/debug/compiler/src/dep.o` | `dbb0fd30da04948256c42cb75480681bab9d1e29482d6e72fd7b3fd3d1d4118d` |
| MonadC `libmonad-compiler.a` | `c799a57b6db073aa1b67f4a7d41ae32040fd592a64e6b030ba66138dafbcb633` |
| MonadC `libmonad-embed.a` | `90843803f288b61318de0eeccde9c7153348e33ad9542a4fe56cadacc9a200e6` |
| MonadC `libmonad-live.a` | `7a6807a68020235d1fd3ad351d138156df6c6781c0c7a8dbaf975c5ad3654b17` |
| MonadC `libmonad.a` | `bfcc96251459e5c7cda9b124dc7aa4dc7e8a5797583c9e77515fe8fa2fd87177` |
| Obsidian `libobsidian.so` | `43495bb02c25628b990a451fddbdae334ea9cc92ff7a0ceef457f7404d42fe8b` |
| Included external header manifest | `412d731cba8fef4a6244550d0019a1ab738c8653a1e98af55f4aa5996890cc21` |

Those link inputs and included headers are preserved in
[`g0-build-inputs-20261009.tar.zst`](g0-build-inputs-20261009.tar.zst) (SHA-256
`ec0544d69090fe83999000f14887d38d8e1b1a04bec825c30c13bb1a9661a873`). The
bundle has its own `SHA256SUMS`; every entry was verified after extraction.
Using the extracted `monadc/` and `obsidian/` trees, the source snapshot was
built twice at the same absolute path. Both clean builds had SHA-256
`a79e56d28cdc3e12124c7acd9f52b65346c191aac99978b24e6f374dd90ef684`.
Extract the source and build-input archives, then repeat the clean build:

```sh
mkdir -p /tmp/glemax-g0-build-inputs-20261009 /tmp/glemax-g0-repro-20261009a
tar --zstd -xf docs/migration/g0-build-inputs-20261009.tar.zst \
  -C /tmp/glemax-g0-build-inputs-20261009
tar --zstd -xf docs/migration/g0-working-snapshot.tar.zst \
  -C /tmp/glemax-g0-repro-20261009a
make -C /tmp/glemax-g0-repro-20261009a clean
make -C /tmp/glemax-g0-repro-20261009a -j16 \
  ENGINE_DIR=/tmp/glemax-g0-build-inputs-20261009/obsidian \
  MONADC_ROOT=/tmp/glemax-g0-build-inputs-20261009/monadc glemax
```

The point, undo/property, marker, and API-arity C-reference outputs were
recaptured from this rebuilt executable; their 52, 8, 4, and 11 report rows
exactly match the frozen TSV files. App fixtures also check keychord dispatch,
self-insert, and word motion. All six Monad fixtures pass against it.
The executable
and its runtime inputs are also preserved in
[`g0-runtime-bundle-repro-20261009.tar.zst`](g0-runtime-bundle-repro-20261009.tar.zst)
(SHA-256 `e55b6f5ce4dba09e09c93f465d3ffc0b06df4c0dfed88f40eba35bbf4eafd78d`).
That bundle contains the executable, `libobsidian.so`, `libmonad-embed.so`, the
Monad core tree, and an internal `SHA256SUMS`; extraction and all checksums
were verified. Recreate the verified test environment and run the fixtures:

```sh
mkdir -p /tmp/glemax-g0-runtime-repro-verified-20261009
tar --zstd -xf docs/migration/g0-runtime-bundle-repro-20261009.tar.zst \
  -C /tmp/glemax-g0-runtime-repro-verified-20261009
(cd /tmp/glemax-g0-runtime-repro-verified-20261009 && sha256sum -c SHA256SUMS)
```

Running the tests from the bundle passes all six fixtures with exit status 0.
Set `LD_LIBRARY_PATH` to its `lib/` directory,
`GLEMAX_BIN` to its `glemax`, and `MONAD_CORE` to its `core/` directory when
invoking `tests/g0/run.sh`.

The same runner accepts `undo-properties`. Its Monad assertions cover the
eight captured text/property restoration and grouped-command outcomes in
[`fixtures/g0-undo-properties-reference.tsv`](fixtures/g0-undo-properties-reference.tsv)
(SHA-256 `870cf2751affa61cc6787c51510304aa71d9f7b0a04d994ed0640aa5e2a0476c`);
the executable test is [`tests/g0/undo-properties.mon`](../../tests/g0/undo-properties.mon)
(SHA-256 `d5f74798898b5ffbb31f6f02e9bab09c531af7aa746ddad4e6372ccd6375d0c5`).
`LD_LIBRARY_PATH=/tmp/glemax-g0-runtime-repro-verified-20261009/lib GLEMAX_BIN=/tmp/glemax-g0-runtime-repro-verified-20261009/glemax MONAD_CORE=/tmp/glemax-g0-runtime-repro-verified-20261009/core tests/g0/run.sh undo-properties`
passes with exit status 0 and prints
`ok: G0 undo and text-property behavior matches captured C data`. The runner
requires an executable and Monad core; both are now in the runtime bundle.

The `markers` fixture captures insertion affinity and deletion collapse from
the archived Glemax marker cases. Its four expected values are in
[`fixtures/g0-markers-reference.tsv`](fixtures/g0-markers-reference.tsv) (SHA-256
`56e36dbf04126f3bbdc5eed2fed1e8c3ade52ad0892ec86e8c0c5d2b35e24b23`); Monad
assertions are in [`tests/g0/markers.mon`](../../tests/g0/markers.mon) (SHA-256
`d2b619afc7289c698c62a771099451d43f331672a1a56178f99370d2b314320d`).
`LD_LIBRARY_PATH=/tmp/glemax-g0-runtime-repro-verified-20261009/lib GLEMAX_BIN=/tmp/glemax-g0-runtime-repro-verified-20261009/glemax MONAD_CORE=/tmp/glemax-g0-runtime-repro-verified-20261009/core tests/g0/run.sh markers`
passes with exit status 0 and prints
`ok: G0 marker affinity and deletion behavior matches captured C data`.

The `api-arity` fixture asserts all eleven captured argument-count outcomes
from the Glemax primitive registry. Reference data is in
[`fixtures/g0-api-arity-reference.tsv`](fixtures/g0-api-arity-reference.tsv)
(SHA-256 `4159f9e511126127ffff485cca54d822859f1d17f4673c5beb634c3b22ed5807`);
the Monad assertions are in [`tests/g0/api-arity.mon`](../../tests/g0/api-arity.mon)
(SHA-256 `53da00697843370a881f1e25a44b09960ae440ff3e26cda15f1004a0ac37579c`).
It passes with exit status 0 and prints
`ok: G0 editor primitive arities match captured C data`. Its arity probe
deliberately invokes functions with placeholder values and catches non-arity
errors as “accepted”; this emits two `insert` wrong-type diagnostics. Those
are probe side effects, not expected application errors. One earlier
fresh-cache run also reported an `ert.mon` delimiter error; that message did
not recur on the final capture. Startup diagnostics remain unstable and are
not part of the frozen API results.

The `keychord` fixture exercises one control chord and one literal key through
the terminal-independent dispatcher. Its report rows are in
[`fixtures/g0-keychord-reference.tsv`](fixtures/g0-keychord-reference.tsv)
(SHA-256 `77136b0f8df2cabc4d75f8d8c99d52414be868b20f5495530e651169e0247a9c`);
the Monad assertions are in [`tests/g0/keychord.mon`](../../tests/g0/keychord.mon)
(SHA-256 `8f91a2015e792a64a29e5291201bb0708d6435aa5a3d08fd3e7172a152b3e466`).
It verifies that `C-a` is handled, literal `a` inserts one character, point
advances to 1 under the native zero-based contract, and buffer contents are
exactly `a`. It passes against the packaged runtime with exit status 0.

The `words` fixture freezes 18 forward/backward word-motion results from the
archived Glemax executable. Its expected report data is in
[`fixtures/g0-words-reference.tsv`](fixtures/g0-words-reference.tsv); assertions
are in [`tests/g0/words.mon`](../../tests/g0/words.mon) (SHA-256
`ced2879615737dcee9110478dbdaeda7516296fe01edb6ee48d48a7e621d4db6`). The
reference TSV SHA-256 is
`9df2803460290ab2bbb1aa1240ccd2822450a8f3e6c41b1c16ba9034a3f2a145`. The cases cover
underscore and punctuation delimiters, digits, a non-ASCII prefix followed by
ASCII words, non-ASCII-only text, zero count, and large positive and negative
counts. These values confirm the source implementation's ASCII-only word
classification; they do not inherit the underscore-inclusive rule from
MonadC's generic `Text.LineEditor` module. The fixture passes against the
packaged runtime with exit status 0 and prints
`ok: G0 word motion matches captured C data`. The archived executable SHA-256
is `a79e56d28cdc3e12124c7acd9f52b65346c191aac99978b24e6f374dd90ef684`.

The `scroll` fixture captures the terminal-independent page-scroll behavior
for `next-screen-context-lines` values 2 and 8. The frozen archived executable
reported `window-start` values 845 and 0 respectively; the expected rows are
in [`fixtures/g0-scroll-reference.tsv`](fixtures/g0-scroll-reference.tsv), and
the Monad assertions are in
[`tests/scroll-context-lines.mon`](../../tests/scroll-context-lines.mon).
Their SHA-256 hashes are `f8f56d8cd1581729d22a852bc24babe41d317997879855108b31ef567843734a`
and `606ec49b14fd8d754ddf6ddff2326a9d8f80fc765285f540fa64619341981637`;
the runner is `tests/g0/run.sh` (SHA-256
`e7b15230326a47d7f7484404b74454f3eb410df71607a47026a40321a311508d`).
`tests/g0/run.sh scroll` replays the assertions. Capture and replay both emit
the existing startup module-verification and profiler-module diagnostics;
the command exits successfully and prints the fixture completion marker.
This is an input/scroll contract fixture, not a GUI render or frame-time test.

The `startup` fixture captures the archived executable's initial scratch-buffer
state in [`fixtures/g0-startup-reference.tsv`](fixtures/g0-startup-reference.tsv)
and asserts each value in [`tests/g0/startup.mon`](../../tests/g0/startup.mon):
current buffer `*scratch*`, point/min/max `0`, and buffer size `0`. Replay it
with `tests/g0/run.sh startup` and the same `GLEMAX_BIN`, `MONAD_CORE`, and
`LD_LIBRARY_PATH` settings above. The archived runtime emitted its existing
LLVM module-verification and profiler-module diagnostics, but exited
successfully and produced all five expected result blocks. These assertions
freeze startup editor state only; they do not certify a clean startup or accept
the diagnostics as expected behavior. SHA-256 values: reference TSV
`fa8161d344bc6f8756bf012c0e8ad38adb1d9b896d1c1f3386cccd4380863910`,
Monad fixture
`fd4146e0492e053b337e6a2e947dcffbcb0e6c3c9b2e0f77e71f98d4c47f1e89`,
updated runner
`a9cf5eb946ae41b90d3bd8104c34475c2396d2d4d0460211aa003887036137ef`.

Together the scroll, keychord, point/buffer-size, and startup fixtures now
cover the terminal-independent scroll, text-input, key-chord, buffer-size, and
startup-state portions of the G0 fixture criterion. GUI rendering and matched
performance counters remain separate open items.

## Isolated dual-executable G0 replay

[`tests/g0/compare.py`](../../tests/g0/compare.py) runs one named G0 fixture
in separate reference and candidate processes, then compares only the ordered
`report-test` blocks. It requires `G0_REFERENCE_BIN`, `G0_REFERENCE_CORE`,
`G0_CANDIDATE_BIN`, and `G0_CANDIDATE_CORE`; optional
`G0_REFERENCE_LD_LIBRARY_PATH` and `G0_CANDIDATE_LD_LIBRARY_PATH` select
different dependency directories. Example:

```sh
G0_REFERENCE_BIN=/path/to/reference/glemax \
G0_REFERENCE_CORE=/path/to/reference/core \
G0_CANDIDATE_BIN=/path/to/candidate/glemax \
G0_CANDIDATE_CORE=/path/to/candidate/core \
python3 tests/g0/compare.py point
```

The runner checks each child test's exit status and completion marker through
`tests/g0/run.sh`, rejects missing report blocks, and fails with a unified
result diff. Comparing the archived binary with itself only verifies the
harness path; it does not establish a Monad implementation or semantic parity.
The archived-runtime self-comparison of the `scroll` fixture passed with two
matching result blocks:
`G0 scroll: 2 result block(s) match`. The harness SHA-256 is
`8ce15a999c9e226755c13c2dc52cf9af6be733707e81776bf65435c42ec7bf86`.

## Obsidian clean-build repair

The Obsidian Makefile used two independent recipes for the Jolt static
archives, both configuring and building into the same CMake tree. A clean,
parallel build could therefore race while generating the precompiled header,
consistent with the pasted GCC bus errors. The recipes are now one GNU Make
grouped target, C/editor objects wait for generated font headers, and the
default `JOBS` comes from `nproc` (falling back to `getconf`) and is passed to
both recursive Make and CMake. The Makefile SHA-256 is
`1d63a7dffbe9668f9a06d6492cb2154552fad7d56388db15615d758e3f03ff26`.
`make clean && make` completed successfully with 16 jobs on 2026-10-09; a
subsequent `make` was an incremental no-op. The Obsidian checkout in this
environment has no Git metadata, so this records the tested file and build
result rather than a repository revision.

## Monad test conventions

MonadC's own library modules, including `core/prelude/Text/LineEditor.mon`,
use typed `define name :: Type` functions and an in-module `tests [N/N]` block
with `assert-eq` assertions, grouped by behavior. The MonadC test guide says
core modules are tested as Monad source fixtures; the in-module tests prove
the typed implementation directly.
The Glemax G0 fixtures are source programs loaded by the application's live
Monad evaluator, which exposes the editor's Lisp-compatible host API; their
test logic is still written in Monad source, while their calls use that
compatibility surface. Keep this distinction explicit: future editor behavior
ported from `src/edit.c` should live in typed Monad modules and use native
Monad tests where the editor runtime can execute that module topology. The
first slice should move pure word classification and boundary scans into
typed Monad and place their direct `tests [N/N]` beside the code. An app
fixture should then exercise the command through the editor boundary. This
pairs a language-level proof with behavior at the real application seam. A C
or Elisp twin must not become the assertion implementation.

## Performance instrumentation audit

Existing instrumentation can supply most CPU and frame data after runtime
startup works:

- `GLEMAX_TRACE=1 GLEMAX_TRACE_JSON=PATH` records scoped monotonic CPU time,
  frame p50/p95/p99/max, and Obsidian frame-stage timings and 2D vertex/payload
  counts. `src/trace.h` lists coverage; the frame sample array caps at 65,536.
- `tests/render/run.py` drives six real GUI scenarios for two seconds per
  sample and validates that each buffer was populated. It aggregates repeated
  render runs and emits per-frame scopes and engine-stage counters. It requires
  a display or `xvfb-run` and cannot pass the current Monad startup failure.
- `GLEMAX_PROFILE_KEY_HOTPATH=1` reports key-event count, command/hook phase
  time, and targeted counters such as undo-pool allocations and keymap/cache
  hits. It does not count all editor callbacks or all allocations.
- Startup scopes exist (`cli_setup`, batch initialization phases), but there
  is no repeated end-to-end startup percentile fixture. Peak RSS can be
  collected externally with `/usr/bin/time -v`; no editor-wide live-heap or
  allocation counter exists.

Two successful serial fresh-cache batch samples for each of the original six G0
fixtures, plus two each for the later `scroll` and `startup` fixtures, are in
[`g0-measurements.tsv`](g0-measurements.tsv); the Linux process-tree sampler is
[`tools/g0_measure.py`](../../tools/g0_measure.py) (SHA-256
`5ed9caafa2ee053d423af75524e5b2c4dbdf5a1a551a597df547ae586867cbde`). These
measurements include application startup, not editor-operation latency.
Scroll/startup samples from the later archived-runtime replay took 23.3–26.7 s
wall time and peaked at 5,816,792–6,328,196 KiB RSS, roughly twice the original
2,579,724–3,085,972 KiB samples. This discontinuity is recorded, not averaged
away; it makes process-state and environment matching a prerequisite for
comparisons. The word-motion second repetition exited with SIGSEGV before
fixture output; an earlier point attempt reported an `ert.mon` compile error
before SIGSEGV. Both failures are recorded in
[`g0-measurement-failures.tsv`](g0-measurement-failures.tsv), and successful
word repetitions 1 and 3 are retained. This instability prevents treating the
measurements as a reliable performance baseline yet.

The additional scroll/startup samples were collected serially against the
SHA-verified runtime bundle with fresh module caches:

```sh
LD_LIBRARY_PATH=/tmp/glemax-g0-runtime-verify-20261009/lib \
GLEMAX_BIN=/tmp/glemax-g0-runtime-verify-20261009/glemax \
MONAD_CORE=/tmp/glemax-g0-runtime-verify-20261009/core \
python3 tools/g0_measure.py --repeats 2 --fixtures scroll startup \
  --output /tmp/g0-measure-scroll-startup.tsv
```

Do not compare a traced run to an untraced run: `clock_gettime` calls and
profile hooks perturb the hot path. Keep build mode, fixture, trace settings,
display server and warmup identical. Frame samples are CPU-side timings; the
render runner does not capture compositor presentation feedback on Wayland.
There are still no matched frame, callback, render or allocation measurements,
and no matched candidate binary. The sampler records process-tree CPU time and
peak RSS only, not live heap or per-operation percentiles; the existing
interfaces and their limits are inventoried above.

## Existing Monad fixture candidates (not yet validated)

The archived tree contains Monad-authored `.mon` inputs, some paired with
legacy Elisp oracles. They are candidates, not golden tests. G0's executable
fixture setup and assertion logic must live in Monad; capture the old C
behavior as expected result data, and do not use the Elisp oracle as a second
test implementation. These are the initial replay set once Glemax can compile
its core:

| Behavior | Monad fixtures |
| --- | --- |
| Movement | `tests/cases/point.mon`, `words.mon`, `wrapped-window-scroll.mon` |
| Editing and buffer size | `tests/cases/point.mon`, `undo-utf8.mon`, `tests/mark-whole-buffer.mon` |
| Undo and text properties | `tests/cases/undo-properties.mon`, `undo-utf8.mon`, `tests/text-properties-kill.mon` |
| Markers | every pair in `tests/cases/markers/`, plus `tests/live-markers.mon` |
| Errors | `tests/cases/api-arity.mon`, `tests/interactive-error.mon` |
| Render scroll and edit input | `tests/render/scenarios/dense-faces-scroll.mon`, `dense-faces-edit.mon` |
| Key chords | `tests/keychord-dispatch.mon`, `tests/keychord-monad.mon` |
| Startup | `tests/scratch-scheme-mode.mon`, plus batch startup in `tests/run.sh` |

The compatibility replay command is
`GLEMAX_BIN=/tmp/glemax-g0-working-snapshot-20261009/glemax tests/run.sh
api-arity point words markers undo-properties undo-utf8 indexing`. It currently
fails before those Monad assertions execute, so these files are candidates, not
G0 expected-state results. Historical renderer JSON under `docs/perf/` has six
scenarios and three repeats, but does not include a source commit or binary
hash; it cannot be attributed to this frozen snapshot and is not accepted as
G0 performance evidence.

## Still required for G0

Run and freeze repeatable behavioral fixtures for editing, undo, markers, text
properties and errors after repairing the compiler/core pairing; expand and
repeat the movement fixture against the paired C reference;
capture terminal-independent render and input fixtures; collect two-run CPU,
heap, frame, callback and render measurements; add a C/Monad dual-run harness;
and publish a reviewed source-to-target owner/deletion map with maintainers
and dependencies. Keep the G0 queue item `DOING` until these proofs exist.
