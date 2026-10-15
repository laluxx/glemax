# Guile 3 embedding research and Glemax restoration evidence

Research date: 2026-10-03. Scope: the migrated Glemax image, Guile's actual
C boundary, and reproducible host workloads. This document distinguishes
documented behavior, directly inspected implementation, measurements, and
optimization hypotheses. Module coverage belongs in the companion feature
audit; loading a module alone does not prove its interactive behavior.

## Versions and reproducible sources

The installed runtime and development package both report Guile **3.0.11**
(`guile --version`, `pkg-config --modversion guile-3.0`). The online
[reference manual](https://www.gnu.org/software/guile/manual/html_node/)
also identifies 3.0.11. Matching source is the
[GNU 3.0.11 release archive](https://ftp.gnu.org/gnu/guile/guile-3.0.11.tar.xz),
SHA-256 `818c79d236657a7fa96fb364137cc7b41b3bdee0d65c6174ca03769559579460`.
It was inspected locally at
`/tmp/glemax-guile-research.Q9lOyX/guile-3.0.11`; that temporary directory
is convenient evidence, not a durable dependency. All Guile source locations
below are relative to the unpacked release and can be reproduced from it.

`guile -c '(write %guile-build-info) (newline)'` reports package buildstamp
`2025-12-01 21:24:56`, `guileversion` 3.0.11, interface `8:1:7`, and CFLAGS
` -I/usr `. Those CFLAGS are exported build information, not proof of the
package's complete optimization command. `ldd /usr/lib/libguile-3.0.so`
shows `libgc.so.1`, GMP, libffi, and libunistring. JIT support was observed:
running a compiled identity with `GUILE_JIT_THRESHOLD=0 GUILE_JIT_LOG=1`
emitted `jit: allocated code arena` and `jit: vcode` messages and returned
42. This proves that this installed binary can JIT; it does not establish
the JIT state of a different run. The parent environment had neither
`GUILE_JIT_THRESHOLD` nor `GUILE_JIT_LOG` set during inspection.

Monad's implementation is currently `../monadc/src/embed/`, with the live
compiler in `../monadc/src/live_eval.c`; the originally mentioned
`src/embedding/` directory is absent. Its architectural contract is
[embedding.org](../../monadc/context/embedding.org). The reusable research
workflow is `/home/l/.codex/skills/guile-embedding-research/SKILL.md`.

## Why common Guile C operations are inexpensive

| Operation               | Guile 3.0.11 mechanism                                       | Actual Monad/Glemax mechanism                                   | Implication                                                    |
|-------------------------|--------------------------------------------------------------|-----------------------------------------------------------------|----------------------------------------------------------------|
| Small integer           | Immediate tagged SCM; no heap object                         | Dynamic `monad_value_make_i64` allocates a value object         | Typed native integers and dynamic handles have different costs |
| Cached variable read    | Validate variable, read its SCM word                         | Check owning thread/space and return a retained value           | Name lookup and cached reads must be measured separately       |
| Pair traversal          | Inline `scm_car`/`scm_cdr` when header configuration permits | Public borrowed accessors avoid retains but remain API calls    | Borrowing removes ownership traffic, not all call/tag overhead |
| Pair creation           | Two-word cell through Boehm allocation                       | Full tracked value struct, child retains, deterministic release | Allocation footprint and reclamation policy matter             |
| Retained procedure call | `scm_call_1` enters Guile's VM calling machinery             | Checked dynamic callback or image closure conversion            | A small arithmetic body does not dominate boundary cost        |
| Compiled typed call     | Ordinary Scheme closure uses SCM/VM convention               | Signature-checked native pointer uses C scalar ABI              | This is a useful design distinction, not equivalent dispatch   |

The representation observation comes directly from `libguile/numbers.h`
(`SCM_I_MAKINUM` shifts the payload by two and adds the integer tag),
`libguile/scm.h`, and `doc/ref/libguile-concepts.texi`. Small integers,
booleans, and the empty list do not require per-value heap allocation.
Pairs and strings do. Guile's universal SCM interface therefore does not
imply that every value is a separately allocated box.
[Data representation](https://www.gnu.org/software/guile/manual/html_node/Data-Representation.html)
and [garbage collection](https://www.gnu.org/software/guile/manual/html_node/Garbage-Collection.html).

Source: `libguile/pairs.h:153` implements `scm_cons` through `scm_cell`;
`libguile/gc.h:161` allocates a `scm_t_cell`; `libguile/gc-malloc.c`
uses Boehm `GC_MALLOC`/`GC_MALLOC_ATOMIC`. By contrast,
`../monadc/src/embed/embed.c`, `struct monad_value`, `value_allocate`,
`monad_value_make_i64`, and `monad_value_cons` show a space pointer, tag,
reference counts, tracking links, and payload union, with explicit child
ownership. This is an inspected implementation difference; it does not
prove that changing Monad to SCM-style tagging would be the best compatible
optimization. The public Monad ABI exposes opaque pointers and permits a
host allocator, so a representation change has ownership/ABI consequences.

## Cached cells, mutable bindings, and calls

Guile exposes a variable object separately from its current value.
`scm_c_lookup` resolves the name, `scm_variable_ref` reads the variable, and
`scm_variable_set_x` replaces its contents. The manual itself demonstrates
caching the variable and dereferencing it on every call. Keeping a procedure
value instead intentionally keeps that procedure even if the variable is
later rebound; caching a cell preserves observation of cell updates.
[Accessing modules from C](https://www.gnu.org/software/guile/manual/html_node/Accessing-Modules-from-C.html).
Source: `libguile/variable.c:89`, `libguile/modules.c`.

Registered C primitives have explicit required/optional/rest arities and
take and return SCM values; `scm_c_define_gsubr` registers and defines them.
[Primitive procedures](https://www.gnu.org/software/guile/manual/html_node/Primitive-Procedures.html).
`libguile/eval.c:494` makes `scm_call_1` delegate to `scm_call_n`.
`libguile/vm.c:1551` sets up call/return VM frames, copies arguments,
establishes register state with `setjmp`, and executes the selected VM
engine. Even JIT-compiled Scheme procedures entered through this API pay
the boundary convention. Source evaluation (`scm_c_eval_string`) adds
reading and evaluation and must not replace retained procedure calls in a
hot-loop comparison. Source: `libguile/strports.c:345`, `libguile/eval.c:669`.

Monad also distinguishes frozen native pointers from live bindings in
`embedding.org`: a frozen pointer intentionally does not observe replacement;
a retained native import loads a live address cell. The dynamic object space
has name indexes and stable binding handles. `monad_dynamic_binding_get`
checks the owner thread and retains the returned value; setters retain the
replacement before dropping the old value and increment a generation.
Eliminating name lookup by caching a binding is valid; caching the value or
the code pointer requires an explicit redefinition contract.

## VM, compiler, and JIT are separate contributors

Guile compiles Scheme through Tree-IL and CPS into bytecode. CPS optimization
includes contification, dead-code removal, common-subexpression elimination,
loop transformations, and range/type inference; liveness analysis determines
VM stack slots. This already avoids some checks and turns suitable recursive
calls into local control flow before JIT compilation.
[Compiling CPS](https://www.gnu.org/software/guile/manual/html_node/Compiling-CPS.html).
Matching implementation: `module/language/cps/compile-bytecode.scm`,
`module/language/cps/optimize.scm`, and the passes they select.

The Guile 3 JIT translates bytecode to native code with Lightening. It is a
template compiler, not an LLVM-style whole-program optimizer or a speculative
type-specializing tracing compiler. Its generated code maintains the VM's
stack, call, continuation, and error model. Bytecode is interpreted until
entry/loop instrumentation requests native compilation; JIT code can return
to interpreted code. Compiler optimization and removal of interpreter dispatch
both contribute to execution speed.
[Just-in-time native code](https://www.gnu.org/software/guile/manual/html_node/Just_002dIn_002dTime-Native-Code.html),
[Guile 3 release](https://www.gnu.org/software/guile/news/gnu-guile-300-released.html).
Source: `libguile/jit.c:60`, `libguile/vm-engine.c:340`.

In 3.0.11 `libguile/jit.c:139` sets the default threshold to **1000 weighted
counter units**, adjustable with `GUILE_JIT_THRESHOLD`.
`libguile/jit.h:52` gives function entries increment 30 and loop iterations
increment 2. Thus “JIT after 1000 calls” is an inaccurate description.
`GUILE_JIT_LOG` can reveal tiering during an experiment. The JIT can be
disabled at build time, and debugging hooks may disable machine-code execution;
runtime version alone cannot certify an individual benchmark's tier.

## Allocation, roots, strings, threads, and errors

Guile uses Boehm GC and discovers roots in registered C stacks, registers,
and static/global data. Arbitrary `malloc` blocks holding SCM fields require
explicit rooting or GC-managed storage; `scm_gc_protect_object` has a matched
unprotect operation. A borrowed resource pointer can outlive the compiler's
last visible use of its SCM owner, so `scm_remember_upto_here_1` preserves
that owner through use. This is a lifetime contract, not just optimization
overhead.
[GC functions](https://www.gnu.org/software/guile/manual/html_node/Garbage-Collection-Functions.html),
[foreign-object memory management](https://www.gnu.org/software/guile/manual/html_node/Foreign-Object-Memory-Management.html).
Source: `libguile/gc.c`, `libguile/gc-malloc.c`, `doc/ref/libguile-concepts.texi`.

Guile strings store Latin-1 or UTF-32 code points internally. UTF-8 conversion
returns a new C buffer and may throw for invalid conversion or embedded NUL
when a NUL-terminated result is requested. Borrowing an internal byte array
as UTF-8 would be incorrect for non-ASCII data. Source:
`doc/ref/api-data.texi:4323`, `:4502`, `:4530`; `libguile/strings.c`.
[Conversion to/from C](https://www.gnu.org/software/guile/manual/html_node/Conversion-to_002ffrom-C.html),
[string internals](https://www.gnu.org/software/guile/manual/html_node/String-Internals.html).
Glemax's Guile benchmark adapter converts every completion candidate to UTF-8
and frees it; its cost is the historical adapter cost, not a lower bound on
possible Guile completion implementations.

Every C thread using Guile must enter Guile mode (`scm_with_guile` or
`scm_init_guile`); blocking outside Guile should temporarily leave it.
`scm_with_guile` uses a continuation barrier. Errors need a catch boundary:
`scm_c_catch` accepts body/handler functions and an optional pre-unwind handler.
Foreign-object finalizers may execute on a dedicated finalization thread,
so editor/Vulkan resource destruction cannot assume render-thread affinity.
These mechanisms cannot safely be omitted just to reduce a benchmark time.
[Initializing Guile](https://www.gnu.org/software/guile/manual/html_node/Initialization.html),
[exceptions and C](https://www.gnu.org/software/guile/manual/html_node/Exceptions-and-C.html).
Matching source: `doc/ref/api-init.texi`, `libguile/threads.c`,
`libguile/throw.c`, `libguile/finalizers.c`.

Monad's public object-space calls check thread ownership and same-space
arguments and return statuses. The compiler/image closure runtime has a
different internal ABI. Glemax must preserve host error delivery when crossing
it. Port identity, close ownership, exceptions, and redefinition need actual
editor regressions in addition to scalar throughput tests; they are observable
parts of the migrated extension language.

## What the actual Glemax bridge spends

`monad_image.c` maintains the persistent `MonadLiveEvaluator`. Its
`runtime_to_lisp`/`lisp_to_runtime` functions cross between compiler
`RuntimeValue` and opaque object-space values. Scalars are converted; lists
are rebuilt; strings are copied; procedures become callable wrappers;
host objects use image-owned opaque tokens. `call_runtime_closure` allocates
an argument vector and converts arguments/results. `published_primitive_call`
does the reverse for C editor primitives and repairs optional/rest ABI shapes.
Those conversion paths, and preserving identity across them, explain more
of the migration risk than the cost of the final native arithmetic instruction.

Existing fast paths already include compiler-owned scalar cells
(`monad_live_evaluator_binding_scalar` and `lisp.c` native scalar slots),
generation-aware image lookup caches (`lispcore.c`), borrowed completion
candidate access (`completion.c`), and module batch compilation. These are
current source observations, not a claim that all editor paths use them.
Runtime import recovery in `published_primitive_call` can search a linked
primitive list when the closure environment is absent; list marshalling also
uses a temporary array before rebuilding the host list. Profile these actual
image crossings before optimizing an isolated object-space accessor.

## Where inference permits specialization

HM inference can justify a monomorphic scalar ABI for a closed definition
and concrete call site. Dependent/ownership/effect evidence can additionally
justify lengths, lifetimes, and safe borrowing. A direct native entry still
needs the matching structural signature, calling convention, artifact identity,
and a retained code owner. Types alone do not establish any of those lifetimes.
This matches Monad's existing native signature/owner contract.

Mutable globals, `eval`, heterogenous lists, optional/rest calls, dynamically
registered callbacks, and runtime redefinition make a boundary open. Preserve
their semantics through checked dynamic values or a specialized call guarded
by a binding/type generation with a defined invalidation/fallback path.
Specializing a live callback forever to the first observed body would change
behavior. An inferred optional parameter must also preserve omitted versus
explicit values, and a parameter used as a Scheme-shaped object must retain
the required identity and mutation behavior. Inference is a tool for eliminating
proven work, not evidence that all runtime object behavior is monomorphizable.

## Matched workload evidence and remaining measurement work

The repository matrix is [tests/bench/README.md](../tests/bench/README.md).
`runtime.c` and `adapter.h` use matched C host loops for Monad/Guile; Elisp
loops are byte compiled. Outputs are checked before timings are accepted.
Backend order rotates and workers run sequentially. Setup/compilation are
excluded; deterministic Monad destruction is timed, while final forced Guile
GC occurs after timing. Garbage collections triggered by allocations are timed.
This permits useful boundary measurements, with explicit reclamation limits.

The pre-research snapshot `build/bench/before-guile-research.json` contains
five checked samples per backend and one external warmup for four rows:

| Workload                    | Monad median (range) | Guile median (range) | Unit     |
|-----------------------------|----------------------|----------------------|----------|
| Cached read                 | 6.90 (6.82–7.15)     | 4.03 (4.01–4.44)     | ns/read  |
| Cached write                | 7.10 (6.94–7.77)     | 2.26 (2.22–2.30)     | ns/write |
| Build/release 256-cell list | 7.99 (7.64–8.11)     | 7.24 (6.37–10.44)    | µs/list  |
| Walk 256-cell list          | 1.16 (1.14–1.36)     | 0.582 (0.578–0.601)  | µs/walk  |

These results show remaining Guile advantages on these dynamic workloads;
the noisy allocation row is especially weak evidence for a small difference.
Recorded flags: Monad perf runtime `-O2 -g -fno-omit-frame-pointer -DNDEBUG`,
workers `-O2 -g`. They are a historical local snapshot, not evidence of an
optimization delivered by this research packet. Build and raw timing artifacts
are regenerated locally and are not committed source.

At research inspection, the Python runner's “warmup” launched a separate
process, so it did not warm the measured worker's JIT. A compiled identity
row entered via the Monad typed C pointer and Guile SCM closure is explicitly
an ABI comparison; Guile tiering initially occurs inside that timed loop.
Startup, compilation, first call, and genuinely in-process warmed calls require
separate rows. Effective JIT environment/build information, CPU model/load,
raw samples and dispersion must accompany new claims. Inspect the runner's
current behavior if it changes; the research finding refers to the inspected
version, not an invariant of the harness.

## Prioritized hypotheses and proof obligations

The user's clarified acceptance target is the embedding README's native ABI:
after checked lookup, use the actual compiler-emitted pointer with no universal
value, allocation, dispatch, or wrapper frame. A small-integer box cache was
explicitly rejected and removed. The object-space measurements below diagnose
the existing dynamic boundary; improving them alone does not meet that target.

Glemax now publishes six nullary integer queries (`point`, `point-min`,
`point-max`, `mark`, `buffer-size-current`, `current-column`) as checked raw
`i64 ()` imports in its same live image. The C image regression executes 100
query calls and asserts zero entries into the generic primitive adapter.
Generated IR contains `call i64 @__glemax_native_query_1()`; this establishes
the query boundary, not that the whole enclosing closure is allocation-free.
Compiler direct-call specialization and host native-pointer allocation proofs
are separate required evidence. No new timing superiority claim follows from
this structural regression.

The compiler's separate closed-call experiment now has a machine-ABI host
regression: an ORC-resolved `int64_t (*)(int64_t)` calls inferred source
functions, checks 100,000 results, and observes zero wrapped
`malloc`/`calloc`/`realloc` calls during that loop. Retained first-class callbacks
and old machine pointers retain their original definitions after redefinition.
Private scalar companions are inlined; a disassembly assertion requires the
tiny arithmetic caller to contain no source-helper call instructions. This is
not a proof about arbitrary recursive/captured/product/variadic functions.

Matched arithmetic measurements use that actual machine pointer and an
equivalent `cc -O2` C function through volatile indirect pointers. Both compute
`42 + (x + 1)` with the same checked checksum, 10,000 in-process warmup calls,
and nine sequential one-million-call samples in alternating backend order.
Inlining the private scalar companions changed the native median from
3.482473 to 1.239032 ns/call; paired C medians were 1.316839 and 1.235164.
The final native/C ratio is 1.003. Host load changed and affinity/governor were
not controlled; these are exploratory shared-host measurements, not a general
ranking or a Guile comparison. The reproducible `--benchmark` host and raw
sample reports are recorded in `../monadc/context/embedding.org` and
`/tmp/monadc-live-raw-20261003-{before,after}.json`.

Cold native-function reflection still requires its own correct closure adapter:
the new query reflection regression exposed a raw result miscast as a runtime
value. Likewise assigning `False` to a native numeric configuration cell
currently preserves its old integer silently. Neither gap is resolved by the
arithmetic benchmark, and no artificial boxed conditional is used to hide it.

1. **Avoid repeated image/object-space conversion on verified hot paths.**
   Cache the stable typed scalar cell or a signature-checked live import,
   with explicit code ownership and redefinition behavior. Compare real
   render/key/timer callback profiles before/after. Prove `set!`, reload,
   wrong-type replacement, and callback failure still reach the host.
2. **Replace inferred closed closure calls with raw native companions.**
   Keep a first-class closure entry only where needed, and dispatch closed
   compiled calls using the solved native ABI. Check recursive calls, captures,
   rest/optional parameters, callbacks and redefinition generations. Prove
   absence of runtime boxing/allocation in generated code and measure actual
   native calls with checked results. Do not promote an unsafe signature.
3. **Reduce temporary allocation only at genuinely dynamic boundaries.**
   Use bounded stack storage for small arities and indexed recovery when
   context is missing. Preserve nested/reentrant calls, optional/rest shape,
   wrong arity, and same-space errors; benchmark image callbacks, not merely
   direct registered C callbacks. No production change is claimed here.
4. **Investigate object-space pair locality only for dynamic data.**
   Guile's compact cells motivate allocator-aware slabs or a smaller pair
   representation. Preserve injected allocator accounting, OOM cleanup,
   borrowed lifetimes, shared-tail identity, and complete deterministic
   reclamation. Measure full allocation/free cycles and peak memory, not
   construction with deferred cleanup alone.
5. **Measure startup separately before changing compilation policy.**
   Guile's bytecode/JIT tiering avoids expensive native optimization on every
   cold function. Monad batching already amortizes work; measure module load,
   failed transaction rollback, first interactive call, and repeated calls
   before proposing a further tier. Retain the single compiler/image.

The focused public/sanitizer commands and restored module behavior are owned
by the coordinator's queue proofs and feature audit. This packet changes
documentation only; it does not mark editor parity, a performance improvement,
or an acceptance gate as complete. General “faster than Guile” or “state of
the art” claims are not supported by these measurements.
