# Runtime and completion comparisons

Run from the Glemax checkout:

```sh
make bench
make bench BENCH_REQUIRE_FASTER_THAN=guile
make bench BENCH_REQUIRE_FASTER_THAN=
make bench BENCH_ARGS='completion-try completion-all --repeat 7'
make bench BENCH_REPEAT=9 BENCH_WARMUP=3
make bench EMBED_BENCH_ITERATIONS=1000000 EMBED_BENCH_CASES='pair-read list-walk'
python3 tests/bench/run.py --repeat 7 --json build/bench/recheck.json
```

The matrix is color-aware when stdout is a terminal. Use `--color always` for
CI annotations, `--no-color` for log files, and `--glyphs ascii` for terminals
without Unicode. Each row shows the three checked statuses, human time units,
Monad-relative ratios (`baseline / Monad`), and the largest sample coefficient
of variation. Green means the lowest median in that row; it does not turn a
timing result into a correctness claim. `NO_COLOR` and `TERM=dumb` disable
automatic color.

`make bench` builds Monad's optimized SDK through `../monadc/./make perf`,
then runs both the 14-row Glemax matrix and the seven-row public embedding C API
matrix. Each matrix has its own checked JSON report. The embedding matrix
also has a strict Guile median gate by default. Requires Guile 3 development
files and GNU Emacs; `EMACS_BIN` selects Emacs. Production Glemax has no Guile
dependency. Build products and JSON reports are under `build/bench/` and
`../monadc/src/embed/build/compare/`.

Each workload prints `[✓ ✓ ✓]` in **Monad, Guile, Emacs** order. A checkmark
means that every warmup and measured execution completed and returned the
expected checksum. `make bench` also requires Monad's median to be strictly
lower than Guile's for every selected workload; ties or losses fail the
command. Set `BENCH_REQUIRE_FASTER_THAN=` to collect measurements without the
speed gates. This applies to both matrices. A wrong result, crash, timeout, malformed output, or missing
backend fails the command. `--allow-missing` permits a missing backend for
correctness, but a required speed baseline must still be present.

The public embedding matrix defaults to one million operations per case and
inherits `BENCH_REPEAT` and `BENCH_WARMUP`. Set `EMBED_BENCH_CASES` to a space
separated subset when investigating a specific workload. Its strict gate is
evaluated per selected row and its separate JSON report is written under
`../monadc/src/embed/build/compare/results.json`.

The 14 Glemax workloads cover indexed binding lookup, cached cell reads and
writes, retained/named host calls, symbol interning, list construction and
release, borrowed list traversal, string allocation, three completion actions,
and compiled language identity and nullary scalar calls. Inventories have
8,192 names, lists have 256 elements, and symbol tests measure existing
interned names.

Setup, source compilation, and teardown are outside operation timings.
Backends execute sequentially, with their order rotated across samples;
`make bench` defaults to two warmups and seven measured samples. Override these
with `BENCH_WARMUP` and `BENCH_REPEAT`; direct runner calls default to one
warmup and five samples. JSON includes raw timings,
checksums, median/min/max/deviation, operation counts, host/build metadata,
worker hashes, versions, commands, and failures.

Interpretation boundaries:

- Runtime workers exercise the real C embedding APIs. Emacs loops and the
  test functions are byte compiled; their loop overhead is included. Monad
  and Guile use matched C host loops. These are host workload timings, not a
  universal ranking of the languages.
- `cached-read` and `cached-write` use a Monad typed dynamic-binding i64
  reference acquired once before timing. Its inline reads/writes access an
  unboxed slot and check the captured generation; writes advance that
  generation. Acquisition validates the owner thread and raw-i64 type. Guile
  uses its public `SCM_VARIABLE_REF`/`SCM_VARIABLE_SET` direct cell macros with
  fixnums, and Emacs Lisp uses `symbol-value`/`set`. The Guile macros assume a
  bound variable and skip per-access checks and generation tracking. The
  general boxed-value API is checked by the seven-row public embedding matrix,
  which `make bench` runs by default.
- `list-walk` reads each Monad cons with
  `monad_value_i64_pair_step_borrowed`, which validates an i64 car and returns
  the scalar plus borrowed cdr in one ABI crossing. Guile uses its inlined
  pair accessors and checked integer conversion. Both traverse the same
  retained 256-element list and sum the values.
- Retained/named calls invoke registered **C** callbacks. `language-call` and
  `language-nullary` separately measure compiler-emitted Monad scalar pointers,
  compiled Guile closures, and byte-compiled Elisp functions. Monad uses its
  typed native ABI, including an exact `void -> i64` entrypoint for the nullary
  row; Guile/Elisp use their ordinary value ABI.
- Guile has no Emacs completion builtin. Its baseline is the list adapter
  from Glemax's Guile implementation, including candidate string copies.
  Monad uses production `completion.c`; Emacs uses its completion builtins.
- Deterministic Monad releases are timed; automatic GC in Guile/Emacs is timed
  when triggered by the workload. The final forced Guile collection is outside
  timing. Small allocation samples can underrepresent deferred collection.
- This suite does not establish JIT startup/reload latency, concurrent reader
  scalability, Unicode case folding, allocator-failure safety for all APIs,
  GUI latency, or complete Guile feature parity.

Correctness checks can also run independently of the host-specific speed gate:

```sh
make test-completion-core
make test-completion-sanitize
bash tests/run.sh completion
python3 -m unittest discover -s tests/bench -p test_runner.py
cd ../monadc
./make test-embed-runtime --sanitize
```

The completion core allocator test checks 100 repeated 4,096-candidate scans:
the common-prefix operation allocates just its returned value/byte buffer,
and every result releases completely. Differential cases cover exact matches,
common prefixes, alist/symbol candidates, predicates, programmed completion,
UTF-8 boundaries, and ASCII case folding through `completion-ignore-case`.

The local 2026-10-02 run validated all thirteen rows (five samples, one warmup).
Monad's completion try/all/exact medians were 236/160/76 µs, compared with
Guile's 495/442/447 µs and Emacs's 400/210/97 µs. Guile remained faster on
cached scalar reads/writes and list construction/traversal. The compiled
identity call measured 2.7 ns for Monad, 56.6 ns for Guile, and 72.3 ns for
byte-compiled Elisp, under the different calling conventions described above.
These measurements are local evidence; rerun on the target machine before
using them to choose an optimization.

The make target runs the benchmark contract tests before measuring. Correctness
marks and the per-workload Guile median gate are reported separately. The speed
gate describes this host and is not a portability claim.

The 2026-10-04 14-row run (`make bench BENCH_ARGS='--repeat 5 --warmup 1
--json build/bench/goal-14-workloads.json'`) checked all 42 backend samples.
Monad's compiled identity and nullary native calls measured 1.4 ns and 1.2 ns,
versus Guile's 52.8 ns and 48.0 ns. Monad still loses to Guile on cached dynamic
cell reads/writes (8.3/7.0 ns versus 3.7/2.0 ns), dynamic list build/release
(8.5 µs versus 6.5 µs), and list traversal (1.4 µs versus 0.50 µs). These
losses remain visible because they measure the dynamic value API; the typed
native rows measure the zero-boxing contract. The full report retains raw
samples, checksums, build metadata, and worker hashes.

The 2026-10-04 compact-cons cycle (`make bench BENCH_ARGS='--repeat 7
--warmup 2 --json build/bench/embedding-cycle-compact48-final.json'`) checks
all 42 backend results and Monad leads Guile on all 14 workload medians. The
dynamic reference writes preserve slot generations, and 48-byte cons cells
reduce traversal cost. Cached reads/writes measure 0.6/0.7 ns versus Guile's
2.6/2.4 ns; list build/release measures 4.6 versus 6.3 µs; 256-cell list walk
measures 435.2 versus 554.7 ns. A separate 1,000,000-iteration, seven-repeat
list-walk run passes the speed gate at 485.1 versus 556.4 ns. All results are
local to this host; see the JSON report for raw samples and provenance.

## Monad function census

`make bench-functions` walks every readable `.mon` file under `lisp/`,
`tests/`, `etc/`, and the repository root. It reports the definition inventory
and a dependency plan, then executes only functions with explicit deterministic
fixtures. The initial safe corpus covers list accessors, `max-int`, `delq`, and
timer record accessors:

```sh
make bench-functions
make bench-functions BENCH_FUNCTION_ARGS='--function max-int --corpus 64 --repeat 7'
make bench-functions BENCH_FUNCTION_ARGS='--inventory-only --no-color'
```

Inputs are seeded, checks are counted inside the timed live-image loop, and a
wrong result, timeout, crash, duplicate/malformed marker, or incomplete sample
fails the row. JSON at `build/bench/functions.json` records source/binary hashes,
fixture values, dependency closure, unresolved external names, parser edges,
raw samples, and skipped functions. The scanner ignores comments and quoted
data and never guesses arguments for effectful or stateful functions. A skipped
function is an explicit coverage gap, not a green result.

This is deliberately a safe first stage of whole-tree fuzzing. The follow-up
will add typed argument generators, isolated editor-state snapshots, effect
budgets, and dependency-aware subprocess reset/replay before expanding the
executed corpus. It must not invoke arbitrary commands, mutate user files, or
claim cross-runtime parity without a matching fixture.
