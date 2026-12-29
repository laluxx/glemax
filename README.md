# Glemax

**An Emacs-oriented editor architecture with a native C core, GPU rendering, and a
single persistent Monad language image — with Guile completely removed from the
production evaluator, runtime, and object-space path.**

<img src="etc/uwu.png" width="220" align="right" alt="Glemax" />

Glemax is a from-scratch editor project that studies how far the behavioral model,
extensibility, and interactive ergonomics of GNU Emacs can be carried onto a modern native
architecture. The editor core is written in C, text lives in a UTF-8 aware rope, rendering
is delegated to the Obsidian GPU engine, syntax trees come from Tree-sitter, and the
extension environment is now Monad itself.

The defining milestone of the current architecture is not merely that Glemax can call Monad.
Monad now owns evaluation, the embedded runtime, and the dynamic object space. A single
persistent Monad image survives for the entire editor session. Batch evaluation, interactive
evaluation, module loading, editor callbacks, user configuration, timers, help reflection,
and dynamic commands all meet at that same image. The production binary is guarded by build,
runtime, and source-purity tests that reject a return of Guile.

> This README documents the current repository as it exists after the Guile-to-Monad
> migration. It deliberately distinguishes implemented behavior from compatibility goals.
> Glemax is ambitious enough that accuracy is more impressive than pretending every Emacs
> corner case has already been reproduced.

## Project status at a glance

| Area                | Current state                                                                                                                                                           |
|---------------------|-------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| Editor core         | Native C editor with buffers, windows, frames, markers, undo, text properties, completion, help, minibuffer, Dired-facing primitives, and interactive command dispatch. |
| Extension runtime   | **Monad only in production.** The build links the Monad compiler/embed/live/runtime libraries directly.                                                                 |
| Dynamic value model | Reference-counted `monad_value_t` object space exposed through the editor Lisp façade; mutable C resources live behind host references.                                 |
| Language image      | One persistent `MonadLiveEvaluator` image per editor session; definitions survive across evaluations and module loads.                                                  |
| Lisp-shaped source  | Shipped editor libraries are `.mon` files written predominantly in parenthesized Lisp syntax; Monad `Syntax` transformers implement macro-like forms.                   |
| Elisp compatibility | A tested convergence target, not a completed claim. Differential tests compare selected contracts with GNU Emacs.                                                       |
| Rendering           | Obsidian GPU engine, multi-frame rendering, face/text-property pipeline, fringe rendering, shader-capable faces.                                                        |
| Parsing             | Tree-sitter integration with shipped parsers/queries for C, JSON, Monad, Python, Rust, Scheme, and Zig.                                                                 |
| Testing             | Differential, integration, purity, hot-path, GUI, sanitizer, persistence, diagnostics, and benchmark suites.                                                            |
| Current snapshot    | `c752f51` — “Stabilize frames, minibuffer layout, and face shaders”.                                                                                                    |

## Why this milestone matters

Replacing an embedded language implementation is usually described as changing an
interpreter. That description is too small for what happened here. Glemax previously
depended on Guile-shaped runtime assumptions. In the current tree, the editor owns a host
adapter while Monad owns the evaluator, runtime, compiler-facing live image, and object
space. This changes the architectural center of gravity of the project.

- There is no production `libguile` dependency in the intended binary.
- The production section of the Makefile is checked so Guile cannot quietly return as a
  build dependency.
- Production C sources are scanned for Guile runtime symbols and compatibility aliases.
- Shipped extension sources use `.mon`; source-purity tests reject the retired `.scm`
  extension.
- Editor primitives are published into Monad as dynamic procedures rather than proxied
  through a second Scheme VM.
- Runtime closures can cross into the editor object space and remain callable from keymaps
  and interactive dispatch.
- C-side editor objects cross the language boundary through opaque/stable host identities
  rather than lossy scalar encodings.
- The image can expose typed scalar query addresses for hot paths, avoiding repeated
  reflection and boxing.
- Compiler/JIT failures and module-load failures are surfaced through Glemax-owned
  diagnostics rather than leaking raw embedding machinery.
- The same persistent image underlies startup files, `--eval`, `--load`, interactive
  evaluation, and extension modules.

That is the foundation required if Glemax is eventually going to host a serious
Emacs-Lisp-compatible surface through Monad rather than keeping a hidden Scheme runtime
alive forever. The project is now in a position where Lisp compatibility can be treated as
front-end semantics and macro lowering, not as “whatever the old VM happened to do.”

## Table of contents

- [1. Project thesis](#1-project-thesis)
- [2. What Glemax is — and is not](#2-what-glemax-is--and-is-not)
- [3. Architectural overview](#3-architectural-overview)
- [4. The Guile-free runtime milestone](#4-the-guile-free-runtime-milestone)
- [5. Monad as the editor language](#5-monad-as-the-editor-language)
- [6. Lisp syntax on top of Monad](#6-lisp-syntax-on-top-of-monad)
- [7. Persistent image semantics](#7-persistent-image-semantics)
- [8. The C ↔ Monad boundary](#8-the-c--monad-boundary)
- [9. Object ownership and identity](#9-object-ownership-and-identity)
- [10. Primitive publication and typed fast
  paths](#10-primitive-publication-and-typed-fast-paths)
- [11. Startup and module loading](#11-startup-and-module-loading)
- [12. Batch and scripting mode](#12-batch-and-scripting-mode)
- [13. Interactive command architecture](#13-interactive-command-architecture)
- [14. Keymaps, key chords, and prefix
  arguments](#14-keymaps-key-chords-and-prefix-arguments)
- [15. Buffers and the rope](#15-buffers-and-the-rope)
- [16. Canonical edit transactions](#16-canonical-edit-transactions)
- [17. Markers, undo, kill/yank, and text
  properties](#17-markers-undo-killyank-and-text-properties)
- [18. Windows and multiple frames](#18-windows-and-multiple-frames)
- [19. Minibuffer, completion, help, and debugger
  reports](#19-minibuffer-completion-help-and-debugger-reports)
- [20. Faces, themes, text styling, and
  shaders](#20-faces-themes-text-styling-and-shaders)
- [21. Tree-sitter and language modes](#21-tree-sitter-and-language-modes)
- [22. Shipped Monad library](#22-shipped-monad-library)
- [23. Configuration and extension examples](#23-configuration-and-extension-examples)
- [24. Testing philosophy](#24-testing-philosophy)
- [25. Differential compatibility testing](#25-differential-compatibility-testing)
- [26. Purity and architecture gates](#26-purity-and-architecture-gates)
- [27. Performance architecture](#27-performance-architecture)
- [28. Benchmarks](#28-benchmarks)
- [29. Build requirements and repository
  layout](#29-build-requirements-and-repository-layout)
- [30. Build, run, test, sanitize, and
  benchmark](#30-build-run-test-sanitize-and-benchmark)
- [31. Command-line reference](#31-command-line-reference)
- [32. Environment variables](#32-environment-variables)
- [33. Compatibility policy and intentional
  differences](#33-compatibility-policy-and-intentional-differences)
- [34. Source-tree tour](#34-source-tree-tour)
- [35. Development workflow](#35-development-workflow)
- [36. Roadmap](#36-roadmap)
- [37. Design principles](#37-design-principles)
- [38. FAQ](#38-faq)
- [39. Glossary](#39-glossary)
- [Appendix A. Monad module inventory](#appendix-a-monad-module-inventory)
- [Appendix B. Theme inventory](#appendix-b-theme-inventory)
- [Appendix C. Tree-sitter inventory](#appendix-c-tree-sitter-inventory)
- [Appendix D. Native command inventory](#appendix-d-native-command-inventory)
- [Appendix E. Test inventory](#appendix-e-test-inventory)
- [Appendix F. Header/API index](#appendix-f-headerapi-index)
- [Appendix G. Repository metrics](#appendix-g-repository-metrics)

## 1. Project thesis

Emacs is powerful because its editor model and its extension model are inseparable. Buffers,
windows, commands, keymaps, variables, hooks, text properties, minibuffers, and help are not
a thin plugin API layered on top of a closed application. They are the application. Glemax
keeps that lesson while deliberately replacing the historical machine underneath it.

The project therefore has two simultaneous goals. First, reproduce the interaction contracts
that make Emacs feel like Emacs: composable commands, prefix arguments, buffer-local state,
inspectable variables, programmable keymaps, recursive minibuffer interaction, modes, hooks,
help, and familiar editing behavior. Second, make those contracts live on data structures
and execution paths designed for a modern native editor: a balanced UTF-8 rope, explicit
ownership, incremental caches, Tree-sitter, a GPU renderer, multiple native frames, and a
compiler-owned embedded language image.

This is why “Emacs clone” and “Monad editor” are both incomplete descriptions. Glemax is a
research-and-engineering project in editor architecture: an attempt to preserve the
programmable-editor idea while making the implementation, embedding boundary, rendering
stack, and performance model independently understandable and testable.

## 2. What Glemax is — and is not

### What it is

- A native editor core written in modern C.
- An Emacs-oriented command and object model with familiar command names and interaction
  patterns.
- A host for one persistent Monad image that owns the production dynamic runtime.
- A Lisp-shaped standard library written in Monad source.
- A test bed for implementing Lisp/Elisp-style semantics through Monad syntax transformers
  rather than a second evaluator.
- A GPU-rendered editor using the Obsidian engine and a face/text-property pipeline.
- A Tree-sitter-integrated editor with incremental syntax state and shipped language
  queries.
- A project that compares selected behavior against real GNU Emacs rather than trusting
  recollection.
- A project that treats hot-path allocation/reflection behavior as a regression-testable
  contract.

### What it is not

- It is not GNU Emacs with a different renderer bolted onto the existing Emacs C core.
- It is not a Guile application anymore; Guile exists only as a benchmark/differential
  reference where explicitly requested by tests.
- It is not yet a complete Emacs Lisp implementation.
- It does not yet promise that arbitrary third-party `.el` packages can be loaded
  unchanged.
- It does not claim full behavioral parity with every GNU Emacs primitive, mode, display
  rule, or package API.
- It does not use garbage collection for the editor Lisp façade; its Monad object-space
  values are reference-counted.
- It is not renderer-dependent in batch mode: `--batch` intentionally avoids display/GPU
  initialization.

Those boundaries are important. They let contributors reason about what is already
architecturally real, what is compatibility work, and what belongs to the longer-term
language-hosting vision.

## 3. Architectural overview

The current system can be understood as six cooperating layers. Keeping the layers explicit
is one of the strongest qualities of the tree: editor state, language state, graphics,
syntax trees, compatibility code, and tests do not need to collapse into one
undifferentiated runtime.

```text
┌──────────────────────────────────────────────────────────────────────────────┐
│                               User / scripts                                 │
│   init.mon · lisp/*.mon · M-x · eval-expression · --eval · --load · tests   │
└──────────────────────────────────────┬───────────────────────────────────────┘
                                       │
                                       ▼
┌──────────────────────────────────────────────────────────────────────────────┐
│                     Persistent Monad editor image                           │
│ MonadLiveEvaluator · definitions · closures · Syntax transformers · docs    │
└───────────────────────────────┬───────────────────┬──────────────────────────┘
                                │                   │
                     RuntimeValue bridge      typed/native queries
                                │                   │
                                ▼                   ▼
┌──────────────────────────────────────────────────────────────────────────────┐
│                     Glemax language host adapter                            │
│ monad_image.c · monad_host.c · lispcore.c · lisp.c · lisp_compat.c         │
│ object-space values · host refs · primitive publication · diagnostics       │
└──────────────────────────────────────┬───────────────────────────────────────┘
                                       │
                                       ▼
┌──────────────────────────────────────────────────────────────────────────────┐
│                          Native editor core                                 │
│ buffers · rope · edit transactions · markers · undo · windows · frames      │
│ keymaps · minibuffer · completion · text properties · faces · file I/O      │
└───────────────────────────────┬───────────────────┬──────────────────────────┘
                                │                   │
                                ▼                   ▼
                    Tree-sitter syntax state    Obsidian GPU engine
                    parsers · queries · spans   frames · glyphs · shaders
                                │                   │
                                └─────────┬─────────┘
                                          ▼
                              interactive editor surface
```

### Layer 1 — native editor state

Buffers, points, marks, windows, frames, undo records, text-property spans, key dispatch
state, minibuffer state, and display caches are native editor structures. They are not
serialized into the language runtime on every event. That allows the editor to maintain
tight invariants and optimize hot loops without forcing every keystroke through reflective
language calls.

### Layer 2 — the editor object-space façade

The public “Lisp” value used by the C side is a `monad_value_t`. `lisp.h` documents clear
ownership rules: constructors return owned references, ordinary arguments are borrowed
unless documented otherwise, and primitive procedures must return an owned reference.
Mutable resources that do not naturally belong in immutable language values live behind host
references.

### Layer 3 — the persistent live evaluator

`GlemaxMonadImage` owns the live evaluator for the session. Top-level definitions become
part of the same image used by subsequent evaluation. This is the semantic shape an editor
needs: defining a function in one interaction must affect the next keypress, help query,
timer callback, or evaluation.

### Layer 4 — Monad compiler/runtime integration

The build links Monad compiler, embedding, live-evaluation, and runtime archives directly.
Glemax does not implement a competing bytecode VM or hidden Scheme interpreter. The host
adapter publishes editor primitives and translates values at the boundary; Monad remains the
language implementation.

### Layer 5 — syntax and rendering

Tree-sitter tracks language syntax, while Obsidian owns the GPU-facing window/rendering
machinery. Faces and text properties connect semantic/editor state to rendering state.
Incremental caches keep routine edits from turning into whole-buffer recomputation.

### Layer 6 — compatibility and proof

Compatibility code and tests encode the contracts the project wants to preserve. Some
contracts are exact assertions; others are report-only surveys where Glemax intentionally
differs or where implementation is still underway. Purity tests separately prove the runtime
architecture, so “tests pass” cannot accidentally mean “we fell back to Guile.”

## 4. The Guile-free runtime milestone

The Makefile states the ownership boundary directly: “Monad owns evaluation, the runtime,
and the object space. Glemax only provides the editor host adapter and native bindings.”
That comment is backed by executable checks, not just documentation.

### Production build proof

- The default build links `libmonad-compiler.a`, `libmonad-embed.a`, `libmonad-live.a`,
  and `libmonad.a`.
- The production source list excludes the retired `lispeval.c` path.
- The runtime purity probe checks that the built binary resolves Monad and does not
  resolve `libguile`.
- The build-purity probe checks the production Makefile section so a Guile package cannot
  be reintroduced silently.
- The source-purity probes scan production C for Guile runtime identifiers and scan the
  repository for retired `.scm` extension files.

### Why Guile still appears in the repository history and benchmark vocabulary

A complete migration should preserve the ability to compare against the thing it replaced.
The benchmark suite therefore still has a Guile backend when Guile is available, and older
comments/function names may retain “scheme” as migration-era terminology. Neither fact means
the production editor has a second evaluator. The purity tests are specifically there to
keep that distinction mechanical.

### Architectural consequence

Once the second VM disappears, editor-language behavior has one source of truth. A command
closure captured in a keymap, a function defined by `eval-expression`, a timer callback, and
a function loaded from a module all inhabit the same live language world. That makes
identity, mutation, documentation, error handling, and performance much easier to reason
about than an architecture that continuously translates between two independent language
heaps.

## 5. Monad as the editor language

Monad is not being used as a command-line helper language around Glemax. It is the embedded
editor language. That distinction shows up in the lifetime of the image, the direction of
primitive publication, the ownership of values, and the fact that the shipped editor library
itself is written in `.mon`.

### Properties Glemax depends on

- Persistent top-level definitions.
- First-class closures that can be retained by editor objects and called later.
- A live evaluator suitable for interactive definitions and module loading.
- An embedding object space that can hold editor-facing values with explicit ownership.
- Opaque values for resources whose identity is native rather than purely structural.
- A syntax object / transformer system capable of expressing Lisp-style derived forms.
- Typed compiled entry points for scalar hot paths when reflection would be too expensive.
- Compiler and evaluator diagnostics that can be adapted into editor-owned reports.

### Why an editor needs a persistent language image

A normal scripting embedding can evaluate a string, return a value, and throw the evaluator
away. An editor cannot. The editor language is part of the session state. A function defined
now may be bound to a key ten minutes later; a variable customized by the user must be
visible to C rendering logic; a timer must retain a closure across many event-loop
iterations; help must inspect definitions that did not exist at startup. Glemax models that
explicitly through `GlemaxMonadImage`.

## 6. Lisp syntax on top of Monad

One of the most interesting consequences of the migration is that Lisp-shaped source no
longer implies a Scheme runtime. The shipped library demonstrates that Monad can serve as
the semantic host while accepting heavily parenthesized, Lisp-like editor code.

```scheme
(define (view-echo-area-messages)
  "Display the recent echo-area messages in the `*Messages*' buffer."
  (let ([messages (get-buffer-create "*Messages*")]
        [window (display-buffer messages)])
    (if window
        (begin
          (set-window-point window (buffer-size messages))
          window)
        messages)))

(keymap-global-set "C-h e"
  (lambda () (view-echo-area-messages)))
```

That surface is useful for two separate reasons. First, it keeps editor configuration
pleasant for people coming from Lisp-family editors. Second, it gives the project a place to
implement compatibility forms as compiler-visible syntax transformations rather than
maintaining a second macro interpreter.

### Macro-like forms already live in Monad

- `progn` is defined as a `Syntax -> Syntax` transformer.
- `defun` and `defvar` lower common Emacs Lisp definitions into Monad bindings;
  `defun` preserves an initial documentation string and accepts untyped
  identifier parameters.
- `defvar` currently lowers to Monad's `define`, so reloading a declaration
  reevaluates its initializer rather than preserving an existing value as
  Emacs Lisp `defvar` does.
- `syntax-lambda` is the compiler-facing constructor used to introduce
  callable lambda syntax without reparsing source text.
- `setq` is defined as a real Monad syntax transformer and lowers to the host assignment
  bridge.
- `define-derived-mode` constructs the target AST directly through Monad syntax helpers.
- The derived-mode source explicitly rejects the old “second macro language” approach and
  keeps mode declarations in one compile-time transformer system.

This is the part of the architecture that makes an eventual Emacs-Lisp-compatible frontend
plausible. Elisp compatibility would still require semantics beyond syntax — dynamic binding
rules, special forms, data model details, reader behavior, condition handling, package
expectations, and many APIs — but those semantics can now be implemented as
language/frontend work over one runtime instead of by secretly embedding Guile forever.

### Important wording

The current repository should therefore be described as **Lisp-shaped Monad with an
Emacs-oriented compatibility layer**, not as “full Emacs Lisp already runs unchanged.” That
distinction makes the achievement credible and gives the future frontend work a clear
definition of done.

## 7. Persistent image semantics

`monad_image.h` describes the core rule: one persistent Monad image owns evaluator state for
the editor session, and definitions made by one evaluation remain visible to subsequent
evaluations. That is the closest architectural analogue to the living Lisp image in Emacs.

### The same image is reused by

- startup library loading;
- the user init file;
- `eval-expression` and related interactive evaluation;
- `--eval` command-line forms;
- `--load` and primitive file loading;
- timer and hook closures;
- keymap-bound Monad procedures;
- help/reflection caches;
- editor callbacks exported into the language;
- batch scripts and regression tests.

### Mutation and cache invalidation

A persistent image creates a performance problem if C asks the evaluator to enumerate or
reflect every binding on every frame. Glemax avoids that by maintaining explicit caches and
typed mirrors. Image evaluation, module loading, and host-side image writes invalidate the
generic boundary cache conservatively; steady-state hot paths can then use stable cached
results without changing semantics.

### Batch loading

The image loader understands multiple top-level forms and supports a batch-module mode.
Parenthesized forms are balanced and loaded as units; Wisp-style declarations can be
separated by blank lines. The batch begin/end path allows materialization to happen once per
file rather than once per top-level form where possible.

## 8. The C ↔ Monad boundary

The boundary between the native editor and the live language is explicit. That matters
because “just cast everything to void pointers” is not a viable embedding architecture once
closures, strings, symbols, lists, opaque editor objects, errors, and long-lived callbacks
need to cross safely.

### Runtime values entering the editor object space

- `nil`, booleans, integers, floating-point values, characters, strings, symbols, and
  keywords are converted into editor object-space values.
- Lists and arrays are recursively converted with a bounded conversion depth.
- Runtime opaque values become stable editor-side opaque/host identities.
- Runtime closures become callable editor procedures so they can be retained in keymaps
  and callbacks.

### Editor values entering the live runtime

- Scalar editor values become the corresponding runtime scalar values.
- Cons lists are reconstructed for runtime calls.
- Editor procedures backed by Monad runtime closures recover the closure context.
- Host references cross as opaque tokens rather than pretending native resources are
  ordinary immutable values.
- A final truthy fallback preserves compatibility for editor objects that do not have a
  richer runtime encoding.

### Boundary-owned values

The image keeps stable owners for values that must survive across the boundary. This is
especially important for retained procedures and foreign editor objects: a key binding must
not become invalid simply because the evaluation that created its closure has returned.

### Bounded re-entry

Callback recursion is bounded. The image currently uses a maximum callback depth of 32 and
reports recursion through the debugger/error path instead of allowing arbitrary host ↔
language recursion to consume the native stack indefinitely. Repeating pathological
callbacks can be quarantined by the bridge.

## 9. Object ownership and identity

Glemax deliberately separates language value lifetime from editor resource lifetime.
`monad_value_t` objects in the editor façade are reference-counted. Buffers, windows,
timers, ports, and similar mutable resources remain native objects and cross through host
references or retained boundary values.

### Core ownership rules

- Constructors return an owned reference.
- Call arguments are borrowed unless a function explicitly takes ownership.
- `lisp_ref` is used when a caller needs to retain a borrowed value.
- `lisp_drop` releases an owned reference.
- Primitive callback arguments are borrowed; the primitive returns an owned result.
- The C editor does not run a separate garbage collector for these values.

### Why stable identity matters

Editor objects are not interchangeable records. The same buffer or window should continue to
be “the same thing” when it crosses the language boundary more than once. Glemax caches or
retains wrappers/host references so identity-sensitive editor code can use object equality
without creating a fresh proxy for every query.

```scheme
(define buf (current-buffer))
(define win (selected-window))

(eq? buf (current-buffer))
(eq? win (selected-window))
```

The precise equality semantics are part of the compatibility layer and should be tested for
each object family. The important architectural property is that native identity is
preserved rather than accidentally replaced by value copying.

## 10. Primitive publication and typed fast paths

The editor publishes C primitives into the Monad image. A published primitive is not a
second implementation of the language; it is the host capability surface through which Monad
code manipulates editor state.

### Generic dynamic procedures

Ordinary editor primitives use a protected dynamic call path. This supports normal
reflection, documentation, `M-x`, arbitrary Monad closures, and error isolation. The same
procedure values can be evaluated, retained, named, and called by the interactive layer.

### Native command fast path

Physical key dispatch has a second path for editor commands implemented natively in C. The
keymap still retains the canonical Monad/object-space procedure for identity, docs, hooks,
and interactive lookup, but the physical event can invoke a zero-allocation native action
directly. This avoids paying the full dynamic boundary cost for every cursor movement or
self-insert while preserving one visible command identity.

### Typed scalar queries

For closed nullary scalar queries, the embedding can publish exact typed schemes and obtain
a stable generated function pointer. The host can then read a compiler-owned scalar using
its actual C ABI instead of constructing `RuntimeValue` objects, boxing into the editor
object space, or enumerating reflection metadata. Hot-path tests protect the requirement
that steady-state frame/config reads do not perform image-wide reflection.

### Why both paths exist

- Dynamic calls are the right default for extensibility.
- Native actions are the right path for fixed editor commands executed at keystroke
  frequency.
- Typed scalar addresses are the right path for stable policy/config values queried every
  frame.
- Keeping all three explicit prevents performance hacks from silently changing language
  semantics.

## 11. Startup and module loading

Startup is staged so the language image exists before the editor asks it to own editor
configuration. The native editor boots the Monad host/image, establishes core language
singletons and primitives, loads foundational `.mon` libraries, registers editor bindings,
loads the larger module tree, then loads the user init file in GUI mode.

Glemax loads Monad core modules and shipped `.mon` libraries by default. A missing or
non-directory `MONAD_CORE` override automatically selects native-only fallback; evaluator
initialization failures also retry without core. For a known-broken core directory, set
`GLEMAX_DISABLE_MONAD_CORE=1`. Fallback skips core imports, shipped `.mon` libraries, and
the user init file.

### Core library ordering

- `lisp/subr.mon` is loaded first as foundational Lisp-shaped helpers and syntax.
- `lisp/timer.mon`, `lisp/minor-mode.mon`, `lisp/derived.mon`, and
  `lisp/progmodes/prog-mode.mon` are loaded early because other modules depend on their
  forms or registries.
- The remainder of `./lisp` is then loaded into the same image.
- Program-mode modules can be loaded after the common programming-mode substrate exists.
- The user init file is loaded after shipped libraries and host bindings.
- A broken user init is diagnosed without turning a recoverable customization error into a
  corrupted second runtime.

### Load paths

| Purpose            | Path                             |
|--------------------|----------------------------------|
| System Lisp        | `/usr/local/share/glemax/lisp`   |
| System themes      | `/usr/local/share/glemax/etc/themes` |
| Development Lisp   | `./lisp`                         |
| Development themes | `./etc/themes`                   |
| User Lisp          | `~/.glemax/lisp`                 |
| User themes        | `~/.glemax/themes`               |

Theme modules are preloaded from every configured load-path directory named
`themes`, in load-path priority order. Relative load paths are resolved when
the editor starts, so later working-directory changes do not break theme
loading.

### Project-local compiled-code cache

On Linux, a checkout build stores Monad REPL/JIT MIMG object images under
`./.cache/glemax/monad/repl/v3` and Monad core objects under
`./.cache/glemax/core`. `.cache/` is ignored by Git. Each MIMG artifact stores
a relocatable object and its source/build fingerprint, not a serialized
process or live Lisp state: startup still rebuilds the evaluator environment
and replays each module's top-level forms, while avoiding repeated LLVM
optimization and machine-code generation. Host callback contexts are resolved
through Monadc's stable MIMG slot symbols and rebound to the new evaluator,
never restored from old process addresses.
When `MONAD_CORE` is unset, a checkout build prefers the sibling
`../monadc/core` tree over an unrelated installed core; set `MONAD_CORE`
explicitly to select another library.

Cache keys use SHA-256 over the Glemax executable, LLVM version and host target,
the complete ordered source history (including source names and text), and the
generated LLVM IR. The source-history fingerprint prevents reusing an object
when a module was compiled against a different earlier startup environment.
Invalid or unwritable cache entries are discarded or bypassed; startup
continues through the normal compiler path.
Set `MONAD_REPL_CACHE_DIR` or `MONAD_CORE_CACHE` to override either project
default. The cache is an acceleration only, not a requirement for startup.

### Init file search order

1. `./init.mon` — convenient for repository/development runs.
2. `~/.glemax` — historical single-file location supported by the current loader.
3. `~/.glemax.d/init.mon`.
4. `~/.config/glemax/init.mon`.

Batch mode intentionally does not load the normal GUI init file. It still establishes the
user directory/load context needed by scripts, but test and automation runs remain hermetic
unless files are explicitly requested.

## 12. Batch and scripting mode

`--batch` is a first-class execution mode rather than “GUI startup with the window hidden.”
The batch path avoids display, GPU, and window initialization; stdout belongs to the script,
while messages and diagnostics are kept separate. Command-line operations are processed
left-to-right, which makes the binary useful as a language/editor automation tool in tests
and shell pipelines.

```bash
# Evaluate a form in a renderer-free process.
./glemax --batch --eval '(display "hello from Monad")'

# Load multiple files into one persistent image.
./glemax --batch \
  --load lisp/subr.mon \
  --load tests/monad-runtime-surface.mon

# Add a load directory, then load by relative name.
./glemax --batch -L ./lisp --load timer.mon

# Run a script and pass the remaining arguments through its argv surface.
./glemax --script path/to/script.mon arg1 arg2 arg3
```

The batch runner exits non-zero on uncaught evaluation failures. The tests deliberately
exercise output flushing and diagnostics so a late failure does not erase all useful
evidence from earlier assertions.

## 13. Interactive command architecture

Glemax distinguishes a callable function from an interactive command, just as an editor
must. Commands can carry interactive specifications, be discovered by `M-x`, be described
through help, be bound to keys, and execute inside an error boundary that returns control to
the editor instead of aborting the process.

### Command lifecycle

1. A native or Monad procedure is registered/published in the editor language image.
2. Documentation and interactive metadata are attached to the canonical procedure
   identity.
3. A keymap or `M-x` retains that identity.
4. The interactive layer determines arguments from the command interactive specification
   and current editor state.
5. Pre-command hooks run.
6. The command executes through the native fast path or protected dynamic path as
   appropriate.
7. Errors are converted into editor diagnostics rather than unwinding past the command
   loop.
8. Post-command hooks and state bookkeeping run.

### Current interactive surfaces

- `M-x` / `execute-extended-command` with completion over interactive commands.
- `M-:` / `eval-expression`.
- `C-x C-e` / `eval-last-sexp`.
- `C-x C-b` / `eval-buffer`.
- `C-x C-r` / `eval-region`.
- `C-h f` callable, `C-h v` variable, `C-h k` key, and `C-h x` command open a
  `*helpful*` buffer. This is Emacs's `helpful.el` (`lisp/helpful.el`), whose
  facts come from an index of the sources, `src/source_index.c`:
  - the signature, documentation, keys in every keymap, aliases, and properties;
  - the references in all Lisp and C files, with the form each is in; "Find all
    references" lists them all in a buffer of their own;
  - the source code with its own highlighting. For a primitive that is its
    function in C, found through its registration, with the comment above it.
- In these buffers `n`/`p` go to the next/previous section and centre it,
  `TAB`/`S-TAB` move between buttons, `RET` follows the button or reference at
  point (in the source code: to the same character in its file), `s` visits the
  definition, `g` updates, and `q` leaves. The text is centred and
  `helpful-body-width` columns wide.
- `find-function`, `find-variable`, and `find-face-definition` use the same
  index, so they go to the body of a C primitive too. From Lisp it is
  `source-definition`, `source-references`, `source-aliases`, and `source-text`.
- The other reports, in `*Help*`, use the read-only `help-mode`.
- `visual-line-mode` (or `word-wrap`) breaks long lines between words;
  `olivetti-mode` also centres the text, `olivetti-body-width` columns wide.
- `C-h f` completion contains callable names only. Its `*Completions*` rows
  show an arrow signature and documentation with Marginalia styling; unknown
  signatures are shown as `? -> ?`.
- Nested minibuffer/recursive-edit paths for interactive reads.

## 14. Keymaps, key chords, and prefix arguments

Key dispatch is layered and generation-aware. The project supports ordinary single keys,
multi-event sequences such as `C-x C-f`, prefix maps, modifier notation, command repeat
events, and numeric prefix arguments. A held key can reuse the binding chosen by its initial
press until a keymap generation or relevant layered-map state changes.

### Why the repeat cache matters

A native GUI can generate many repeat events while a key is held. Resolving the entire
layered keymap on every repeat would convert a simple cursor movement into unnecessary
allocation and lookup traffic. Glemax therefore caches the resolved repeat binding and
invalidates it when rebinding or mode/keymap changes make reuse unsafe.

### Prefix arguments

- `C-u` starts the universal-argument flow.
- `C--` supplies a negative prefix.
- `C-0` through `C-9` build digit arguments.
- The command loop owns prefix state between physical events.
- Direct Lisp calls temporarily supply command arguments without permanently corrupting
  command-loop prefix state.
- Regression cases compare the observable prefix contract against GNU Emacs.

`C-x C-+` / `C-x C-=` and `C-x C--` change the current buffer's text scale;
`C-x C-0` resets it, including any Ctrl-wheel scaling.  Ctrl-wheel changes the
buffer under the pointer without changing the selected buffer or installing a
transient keymap. The repeat map remains active only for its scale keys;
movement and other non-scale input fall through normally and end the map.
`C-x x t` toggles line truncation directly and ends the repeat map; it is not a
text-scale command. `C-g` cancels the map explicitly. Entering the minibuffer
also cancels it, so a literal `-` cannot be intercepted as a zoom command. The
default mode line includes `%ts` in `mode-line-misc-info`, which displays the
current buffer's nonzero `(+N)` scale.
`text-scale-mode-step` controls the multiplicative step size.
`C-M-+`, `C-M-=`, `C-M--`, and `C-M-0` adjust the global default-face height.
Buffer-local relative face remapping accepts face-symbol specifications, and
supported face-attribute plists for `:height`, `:family`, `:foreground`,
`:background`, `:weight`, `:slant`, `:underline`, and `:strike-through`.
Relative `:height` factors and `lighter`/`bolder` weights are recognized; the
renderer reduces relative weights to its supported normal/bold choices.
`buffer-face-mode` accepts one face symbol or supported attribute plist;
relative attribute remaps are ordered ahead of absolute face remaps.
This is not full `face-remap.el` parity: aggregate face specs, per-frame
attributes, font/fontset attributes, indirect-buffer cloning, pinch input,
display-derived scale limits, variable watchers, and optional frame resizing
are not implemented.

```scheme
(keymap-global-set "C-x C-f" find-file)
(keymap-global-set "C-x 2" split-window-below)
(keymap-global-set "M-f" forward-word)

(define (insert-banner)
  "Insert a short banner at point."
  (interactive)
  (insert "=== Glemax ==="))

(keymap-global-set "C-c b" insert-banner)
```

The Emacs spellings work too, so an init file can say
`(global-set-key (kbd "C-c b") 'insert-banner)`, `(local-set-key ...)` or
`(define-key global-map (kbd "C-c b") #'insert-banner)`; `key-binding` and
`lookup-key` answer what a key runs.

`string-match`, `re-search-forward`, `query-replace-regexp` and the other
functions that take a regular expression use Emacs syntax (`\\(...\\|...\\)`,
`\\_<`, `*?`, `[[:alpha:]]`). `string-match` returns the index of the match;
`match-string` and `match-beginning` tell about its groups.

## 15. Buffers and the rope

A buffer is a native editor object built around a UTF-8-aware rope rather than one
contiguous mutable string. The rope is a red-black tree with capacity-reserved leaves,
subtree weights, pooled nodes, and separate byte/character/newline accounting. Small edits
within a leaf use in-place moves while capacity remains; edits that cross leaves retain the
balanced split/concat path. This gives the editor efficient random edits without giving up
Unicode-aware character coordinates.

### Rope properties

- Red-black balancing gives logarithmic structural operations.
- Subtrees maintain byte, character, and newline weights.
- Leaves reserve spare capacity for local insertions; same-leaf deletions compact bytes in
  place, while boundary-crossing edits use the structural fallback.
- Character-to-byte and byte-to-character conversion are logarithmic queries.
- Insertion and deletion are available in both byte and character coordinate forms.
- Split, concatenate, substring, line lookup, and chunk iteration are first-class
  operations.
- Leaves are immutable; edits split or replace leaves rather than mutating them in place.
- A small node pool reduces repeated allocator traffic.
- Internal traversal stacks are dynamically grown instead of using fixed-depth arrays.
- The rope exposes UTF-8 validation and encode/decode helpers.

### Buffer state beyond text

The rope is only the storage layer. `Buffer` also carries point/mark state, visited file
metadata, text properties, local-variable alists, active minor modes, a local keymap,
Tree-sitter state, undo state, markers, edit serials, read-only/modified flags, newline and
wrap caches, text-scale state, face-shader edit events, and transaction metadata.

### Character coordinates are deliberate

Most public editing positions are character positions even though UTF-8 storage uses
variable-width bytes internally. This prevents a multibyte code point from becoming two or
four cursor positions. The project still keeps byte conversions available where parsers or
I/O need them.

## 16. Canonical edit transactions

`buffer_edit.c` centralizes mutation so one text edit can update all dependent editor state
under one contract. This is a critical design choice: directly splicing the rope from
unrelated commands would make markers, undo, Tree-sitter, windows, text properties, and
caches drift out of sync.

### A canonical mutation updates

- the rope text;
- buffer point and mark constraints;
- moving markers;
- window points that refer to the edited buffer;
- text-property coordinates;
- Tree-sitter edit information / parse invalidation;
- newline and layout caches;
- modified/edit serial state;
- undo history;
- face shader insertion/deletion event anchors where applicable.

### Grouped edits

Native transformations can enter an edit scope so a sequence of primitive changes becomes
one undo unit. The source explicitly warns that these C-only scopes must not span a language
callback capable of nonlocal exit. That keeps transaction ownership obvious and avoids
half-committed native/editor state when user code throws.

## 17. Markers, undo, kill/yank, and text properties

### Markers

Markers are moving native positions associated with buffers. Edits adjust them according to
insertion/deletion semantics, and buffer destruction detaches them so a language-visible
marker cannot retain a dangling pointer into freed editor memory. Differential tests cover
movement and buffer-lifetime detachment.
Monad finalizers only enqueue markers under a mutex; editor-thread safe points drain that
queue and perform registry cleanup. Ordinary edits take an atomic fast path instead of
scanning the global marker registry, while markers attached to the edited buffer still
receive their required position adjustments.

`live-marker-set`, `live-marker-jump`, `live-marker-delete`, and
`live-marker-list` provide named, buffer-local live markers. They use the native
marker objects, so edits move their positions without file watchers or edit
callbacks. These markers are intentionally in-memory only; killing a buffer
discards its named-marker registry.

### Undo

Undo records are per-buffer and pooled. Records can preserve deleted text and text-property
snapshots, including Unicode edits. The hot path uses freelist reuse to avoid turning every
single-character edit into fresh allocator traffic. Regression cases specifically exercise
UTF-8 undo and property restoration.

### Kill/yank properties

Killed text can carry text properties with it. When the text is yanked, those properties are
restored rather than flattened into plain characters. This is tested because it is exactly
the kind of compatibility detail that is easy to miss in an editor rewrite.

Killed text is offered to GLFW's system clipboard for use while Glemax is
running. Clipboard ownership after Glemax exits is not guaranteed.

### Unified text-property store

The current text-property implementation uses one sorted flat span array for Tree-sitter
faces and persistent properties. Queries use binary search. Tree-sitter can replace a
visible range atomically, while ordinary property operations handle small overlapping
regions. A lazy-shift scheme avoids walking an entire very large span set after an edit near
the beginning of a file.

### Lazy shift model

- Visible spans are shifted immediately when an edit changes their coordinates.
- Far-away spans record a pending delta instead of being rewritten immediately.
- When scrolling makes later spans relevant, the pending shift is applied up to the new
  visible range.
- The design aims to make per-keypress cost track visible semantic content rather than
  total file size.

## 18. Windows and multiple frames

Glemax separates buffers, windows, and native frames. Buffers are globally shareable. A
window is a view onto a buffer with its own point/scroll/layout state. A graphical frame
owns an Obsidian native window plus its own window tree and minibuffer window.

### Window tree

The window manager is a binary split tree. Internal nodes represent horizontal or vertical
splits and carry split ratios; leaves display buffers. This supports Emacs-style operations
such as split-window-below, split-window-right, delete-window, delete-other-windows,
other-window, balancing, and fit-to-buffer behavior without treating layout as a flat list.

### Frame ring

- All live frames remain visible and are rendered during the same editor tick.
- Selecting a frame changes logical focus; it does not hide or destroy other frames.
- New frames inherit the selected frame size, following the familiar Emacs behavior.
- Frame cycling walks a live ring; a single frame cycles to itself.
- Each frame has a stable frame number/generation used to keep foreign wrappers from
  silently targeting stale native objects.

### Rendering all frames

The main loop preserves per-frame selected state while rendering each live native frame.
Nested minibuffer/recursive-edit paths also render all frames so entering an interactive
prompt does not starve secondary windows.

## 19. Minibuffer, completion, help, and debugger reports

### Minibuffer

The minibuffer is not a one-off modal dialog. It is part of the editor object model and can
run a recursive interaction loop while the rest of the editor remains responsive. History,
completion navigation, dynamic resizing policy, keymaps, and interactive command reads are
implemented around that model.

Completion rendering is a Monad callback contract. The editor supplies the
state `(INPUT CANDIDATES SELECTED-INDEX TOTAL)` to the registered renderer
while the active minibuffer buffer is current. A renderer inserts its own
face-bearing rows after the input; the editor excludes that rendered suffix
from future input/completion scans and resizes the minibuffer to the inserted
line count. C owns input boundaries and window layout, not candidate
formatting. Vertico uses this contract and renders only candidate rows, without
a count banner. Other modules can render completion content without adding
candidate-row formatting to the editor.
`vertico-mode` installs a buffer-local minibuffer keymap: `TAB` inserts the
selected candidate, `RET` accepts it, arrows and `C-n`/`C-p` move selection,
and `M-<`/`M->` select the first/last candidate. `vertico-count` sets the
visible row limit, `vertico-scroll-margin` keeps context around the selection,
`vertico-preselect` chooses the initial prompt/first-candidate policy,
`vertico-cycle` controls whether movement wraps, and `vertico-resize` controls
automatic minibuffer height.
The optional `lisp/vertico-directory.mon` extension adds directory-aware RET,
DEL, and M-DEL behavior when `vertico-directory-mode` is enabled.
The optional `lisp/vertico-unobtrusive.mon` extension temporarily limits the
candidate count to one and restores the previous value when disabled.
The optional `lisp/vertico-flat.mon` extension renders candidates horizontally.
The optional `lisp/vertico-reverse.mon` extension reverses displayed candidate
order and minibuffer next/previous navigation.
The optional `lisp/vertico-grid.mon` extension renders candidates in a
column-major grid with grid-column navigation.
The optional `lisp/vertico-indexed.mon` extension labels visible candidates
with their indices.
The optional `lisp/vertico-mouse.mon` extension enables clicking a rendered
candidate to select and accept it; load it and enable `vertico-mouse-mode`.

- `M-:` uses the minibuffer completion state with function and variable names.
  Function candidates show their inferred type signatures; variable
  candidates show their runtime type category. Both type fields use the
  Marginalia type face. Completion is advisory: `RET` evaluates an arbitrary
  expression even when it is not itself a function or variable candidate.
  `load-theme` completion rows show enabled state, description, and source path;
  `find-library` rows show loaded state, first-line source summary, and resolved
  path. Annotation fields are aligned, truncated on UTF-8 character boundaries,
  summaries use the Marginalia documentation face, and paths use
  `marginalia-file-name`. Library summaries come from source
  header comments; modules without a header summary leave that field blank.
  Custom renderers can request the same metadata with
  `(minibuffer-completion-annotation CANDIDATE STYLE)`, where `STYLE` is
  `variable`, `function`, `expression`, `library`, or `theme`; omitting STYLE
  uses the active minibuffer reader's annotation style.
- `C-c` remains a prefix for existing `C-c p` and `C-c n` commands. Use
  `C-c C-c` or `C-x C-c` to quit.

### Completion core

The completion core has a deliberately pure object-space API: candidate scans do not call
the editor, compiler, renderer, or name lookup. Inputs are borrowed and results are owned.
The core supports TRY/ALL/TEST-style actions and has dedicated C unit tests plus sanitizer
coverage.

### Help

- `describe-function` renders function metadata and documentation.
- `describe-variable` renders current values and variable documentation.
- `describe-mode` / `C-h m` reports the selected or supplied buffer's major
  mode, active local/global minor modes, and available mode documentation.
  Local and global minor-mode details appear on separate form-feed-delimited
  pages in `*Help*`; mode names are buttons that open their function reports,
  and major modes declared with `define-derived-mode` retain their
  documentation on the mode procedure. Major-mode and mode-name assignments
  remain local to the target buffer, and `describe-mode` restores its caller's
  current buffer after preparing `*Help*`.
- `describe-keymap` / `C-h K` lists the bindings in the local keymap with
  command names and documentation; Lisp callers may pass another keymap.
- `C-h a` restricts results to interactive commands, labels each result as a
  command, and opens its full report from the symbol button; variables are
  excluded from its candidate list.
- The help guide, binding list, and command apropos reports use the shared
  `help-mode` display path; report section titles support `n`/`p`
  heading navigation.
- `describe-key-briefly` resolves the active keymap surface.
- `C-h t` searches Monad functions by inferred type signature. Enter a type
  fragment such as `String ->`; matching functions appear as buttons in the
  `*Apropos*` buffer, with `n`/`p` navigation and `RET` to open function help.
  The prompt completes known type names from the live image. Editor values such
  as buffers do not yet have nominal Monad types, so a `Buffer` query currently
  has no matches.
- `describe-face` provides face previews using actual face text properties.
- `C-h ?` opens the help guide; `C-h b` lists global bindings and `C-h a`
  searches command names with regular expressions; `C-h d` searches function and
  variable names and documentation.
- Monad definitions retain their source file, line, column, and named
  parameters through the live image. Help reads this metadata on demand, so
  reports can show real signatures and locations, and `C-h 4 s` visits the
  source for the last described definition, without adding work to key dispatch.
- Help caches are demand-driven and explicitly invalidated when the live image changes.

### Programming buffers

The initial `*scratch*` buffer uses `scratch-mode`, derived from `scheme-mode`,
including when reopened through `scratch-buffer` or recreated through `C-x b`;
`C-j` evaluates and prints the preceding Scheme expression. Scratch inherits
the startup working directory, so relative `find-file` paths resolve from the
project directory. `prog-mode-hook` runs for derived programming modes;
`init.mon` uses it to enable `rainbow-delimiters-mode` in those buffers.

### Debugger reports

The debugger report renderer is pure with respect to editor and Monad state. The failing
evaluator is not recursively re-entered just to format its own failure.

In the editor an error opens `*Backtrace*` (`lisp/backtrace.el`): the error as Emacs
writes it, then the calls that were active, innermost first. A call unfolds to its source,
with a mark at the line that made the next call. The keys are in the header line: `n`/`p`
go between frames, `TAB` folds one and `v` all, `RET` describes the function, `s` visits the
source, `d` shows the details, `e` evaluates, `g` runs the command again, `w` copies the
report, `l` and `r` go through the errors of the session, `c` and `q` leave. The window takes as many
lines as the report has, up to half of the frame. The C renderer remains for `--batch` and
for errors that come before the library is there.

### The profiler

`lisp/profiler.el` is the file of Emacs; `lisp/profiler-native.el` has below it what is
written in C there. `M-x profiler-start` completes over `cpu`, `mem` and `cpu+mem`. With
`profiler-report-on-stop`, which `init.mon` sets, `profiler-stop` shows the report.

### The tutorial

`C-h t` runs `lisp/tutorial.el` of Emacs on the tutorial of Emacs, so the text, the notices
about changed keys, and saving the position are the same. `lisp/tutorial-look.el` adds
colours and a box at each exercise, ticked when its keys have been typed; the header line
counts them. `(setq tutorial-look nil)` leaves the plain text.

### Emacs Lisp

Files of Emacs Lisp are loaded as they are (`src/elisp.c` reads them, `lisp/elisp.el` has
the functions that they expect). `outline.el` is not changed at all; `porg.el`,
`profiler.el`, `button.el` and `tutorial.el` have a few lines marked with `Glemax:`.
`tests/emacs.sh` compares what programs print here and in Emacs. Known differences:

- positions in a buffer begin at 0;
- a file that redefines a function of the image is compiled, not interpreted; the forms of
  such a file can call its functions, but not find them by name (`funcall`, `mapc`) before
  it is loaded;
- conses cannot be changed: `setcar` and `setcdr` work on a place, not on a shared list;
- `prin1` writes a newline as `\n`, and `(quote a)` in full;
- `kill-ring` is not a variable; use `current-kill`;
- to redefine a function of the image in a file that is loaded starts the compiler, which
  takes some seconds; new functions are interpreted at once.

## 20. Faces, themes, text styling, and shaders

Faces are the bridge between semantic text state and GPU presentation. A face can carry
foreground/background information and additional display attributes, while text properties
assign faces to ranges. Themes are ordinary Monad modules that configure this surface.
Interactive `M-x load-theme` prompts with completion from available theme names.
Minibuffer completion commands use native dispatch so recursive `M-x` completion does
not re-enter the same host callback bridge.

### Face operations

```scheme
(face-foreground 'default)
(face-background 'default)

(set-face-foreground! 'mode-line "#ff6aa9")
(set-face-background! 'cursor "#303030")

(put-text-property 10 50 'face 'bold)
(get-text-property 25 'face)
(remove-text-properties 10 50 'face)
```

### Shader-capable faces

The face system can also select shader behavior. Shader faces inherit the shader,
insertion/deletion shaders, target, and parameters through `:inherit`; child faces can
override any individual attribute. Built-in shader names resolve to stable shader IDs,
while numeric IDs remain available for custom shader dispatch. Glemax tracks edit-event
anchors so effects remain associated with logical text changes rather than screen pixels
that happen to occupy the same place after scrolling.

```scheme
(set-face-attribute 'font-lock-keyword nil
  :shader 'prism_flow
  :shader-on-insert 'warning_bloom
  :shader-on-delete 'ember_dissolve
  :shader-target 'foreground-background
  :shader-params '(1.5 0.12 0.25 0.0))
```

`soft_bloom` adds a bounded, glyph-local halo (`:shader-params '(r g b strength)`).
It does not blur the whole frame. `glass_proximity` adds a red glass-like tint and
specular edge as the pointer approaches text; its first two parameters are radius
in screen pixels and tint strength (`:shader-params '(72 0.82)`). Both effects
follow face inheritance. The pointer position is supplied to the 2D renderer once
per frame; unavailable pointer state disables the proximity effect.

### Text scaling

Text scaling is buffer-scoped by default. Keyboard commands and Ctrl-wheel can adjust the
target buffer, while the global mouse-wheel variant intentionally applies a global change.
Tests protect scope so a local zoom cannot accidentally become a hidden frame-wide setting.

### Theme inventory

The current snapshot ships 23 Monad theme modules, including Modus variants, Kaolin
variants, Nord, Tomorrow Night, Monokai/Ristretto, Molokai, City Lights, Dark+, Dark One,
Flatwhite, and The Matrix. `all-themes-monad` and source-inventory tests ensure the theme
surface remains loadable as the runtime evolves.

## 21. Tree-sitter and language modes

Tree-sitter supplies incremental concrete syntax information. Glemax keeps parser state on
the buffer, propagates edits through the canonical mutation path, and uses mode-provided
queries to generate face spans. That lets syntax highlighting evolve independently from the
language runtime: a mode can be written in Monad while its parser is a Tree-sitter grammar.

### Shipped parser families

- C
- JSON
- Monad
- Python
- Rust
- Scheme
- Zig

### Mode hierarchy

`prog-mode.mon` provides the common programming-mode substrate. Individual mode modules
define keymaps and Tree-sitter highlight queries, then derive their major-mode behavior
through the Monad syntax transformer infrastructure. `files.mon` maps filename extensions to
modes and runs `find-file-hook`.

### Incremental behavior

The C-mode regression suite includes both ordinary Tree-sitter query coverage and explicit
incremental-highlighting scenarios. The goal is that an edit updates the affected parse and
property region rather than forcing an unconditional full-buffer rehighlight on every key.
During a held-key repeat, Tree-sitter buffers keep applying incremental tree edits but defer
the parser/highlight refresh until the last repeated key is released. This avoids parsing the
same growing token on every repeat; fundamental-mode buffers and initial key presses remain
immediate.

## 22. Shipped Monad library

The editor library is part of the architecture, not an afterthought. The current checkout
contains 34 `.mon` modules under `lisp/`. Together they provide foundational syntax/helpers,
timers, minor/major-mode infrastructure, Dired and Diredfl, comment-aware TODO highlighting,
search, paren highlighting, rainbow modes, savehist, which-key, Tree-sitter exploration,
frame wrappers, file-mode selection, and language modes.

| Module                           | Role                                                                                                                                  |
|----------------------------------|---------------------------------------------------------------------------------------------------------------------------------------|
|| `lisp/subr.mon`                  | Foundational Lisp-shaped helpers, booleans, prefix maps, symbol/list helpers, and `Syntax -> Syntax` definitions such as `progn` and `setq`. |
| `lisp/timer.mon`                 | Timer records, monotonic deadlines, pre-callback repeat scheduling, callback-safe cancellation, and host-backed deadline identity.     |
| `lisp/minor-mode.mon`            | Minor-mode registry, metadata, local/global toggling, mode hooks, and declaration helpers.                                            |
| `lisp/derived.mon`               | Buffer-local major-mode metadata plus the `define-derived-mode` syntax transformer.                                                   |
| `lisp/progmodes/prog-mode.mon`   | Base `prog-mode`/`special-mode` maps and programming-mode foundation.                                                                 |
| `lisp/dired.mon`                 | Directory listing mode with navigation, file operations, refresh, and reversible Emacs-style detail invisibility.                    |
| `lisp/diredfl.mon`               | Diredfl face attributes and reversible local/global Dired fontification for names, suffixes, permissions, dates, numeric fields, and flags. |
| `lisp/face-remap.mon`            | Buffer-local symbol/plist face remapping, relative-attribute ordering and cookies, buffer-face modes, and global text-height adjustment. |
| `lisp/hl-todo.mon`               | Tree-sitter comment-only TODO highlighting, refresh-on-edit behavior, keyword navigation, and TODO occurrence listing.                 |
| `lisp/files.mon`                 | Automatic mode selection and find-file hook plumbing.                                                                                 |
| `lisp/info.mon`                  | Partial Info browser for plain and gzip-compressed manuals: cross-manual navigation, Emacs-style programmed completion for manual and node names, history, case-insensitive index search, node-scoped menu traversal, clones, hierarchical TOC/history reports, semantic faces, hidden note/menu targets, and `G` web navigation through `xdg-open`. This is not yet a full `info.el` port; mouse/toolbar/header-line behavior and several customization options remain unsupported. |
| `lisp/find-func.mon`             | Load-path library lookup, configurable completion, noselect/selected definition navigation, optional global bindings with restoration, and post-visit hook. |
| `lisp/frames.mon`                | Language-level wrappers around native frame operations.                                                                               |
| `lisp/isearch.mon`               | Incremental search state machine, overlay state, wrapping state, and isearch keymap.                                                  |
| `lisp/keymap.mon`                | Language-side keymap convenience surface.                                                                                             |
| `lisp/minibuffer.mon`            | Minibuffer mode, completion/history defaults, and minibuffer keymap behavior.                                                         |
| `lisp/help-fns.mon`              | Major/minor mode reports and keymap documentation with navigable mode links.                                                          |
| `lisp/live-markers.mon`          | Buffer-local named markers with set, completion-driven jump, delete, and list commands.                                               |
| `lisp/paren.mon`                 | Configurable show-paren logic, idle scheduling, native scanner integration, mismatch behavior, and mode state.                        |
| `lisp/rainbow-delimiters.mon`    | Depth-based delimiter faces and enable/disable lifecycle.                                                                             |
| `lisp/rainbow-mode.mon`          | Full-token hex color faces with WCAG luminance-selected foregrounds, custom black/white faces, bounded edit-region refresh, and cleanup. |
| `lisp/savehist.mon`              | Persistent history serialization/loading and periodic autosave through timers.                                                        |
| `lisp/treesit-explorer.mon`      | A read-only syntax-tree explorer derived mode with source-buffer tracking and navigation.                                             |
| `lisp/abbrev.mon`                | expansion of abbreviations and completion of words. |
| `lisp/bookmark.mon`              | set bookmarks, maybe annotate them, jump to them later. |
| `lisp/buff-menu.mon`             | interface for viewing and manipulating buffers. |
| `lisp/cus-start.mon`             | Variables that the editor itself obeys. |
| `lisp/display-line-numbers.mon`  | interface for `display-line-numbers'. |
| `lisp/global-keys.mon`           | the default global keys of Emacs. |
| `lisp/grep.mon`                  | run grep, go to matches; projects and definitions. |
| `lisp/help-keys.mon`             | help about keys and commands, after help.el. |
| `lisp/helpful.el`, `lisp/helpful-lib.el` | The `*helpful*` buffers, from Emacs's `helpful.el`, and the parts of `dash`, `s`, and `f` they use. |
| `lisp/rx.el`                     | The `rx` macro and `rx-to-string`. |
| `lisp/olivetti.mon`              | `olivetti-mode`: centred text of a limited width. |
| `lisp/kmacro.mon`                | keyboard macros, after kmacro.el. |
| `lisp/marginalia.mon`            | Annotations of completion candidates. |
| `lisp/misc.mon`                  | commands about frames, the display and files. |
| `lisp/nerd-icons.mon`            | Icons for files, directories and modes. |
| `lisp/paragraphs.mon`            | sentences and transposition, after paragraphs.el and. |
| `lisp/rect.mon`                  | rectangles, after rect.el of GNU Emacs. |
| `lisp/register.mon`              | register commands, after register.el. |
| `lisp/replace.mon`               | occur and lines that match, after replace.el. |
| `lisp/simple.mon`                | basic editing commands, after simple.el. |
| `lisp/window.mon`                | window commands, after window.el. |
| `lisp/which-key.mon`             | Idle prefix discovery, bottom-positioned popup window lifecycle, styled command-doc echo options, and global mode lifecycle.       |
| `lisp/backtrace.el`              | `*Backtrace*`: folding frames with their source, history of errors, keys. |
| `lisp/profiler.el`, `lisp/profiler-native.el` | the profiler of Emacs, and what it calls in C. |
| `lisp/outline.el`, `lisp/porg.el` | outline mode of Emacs, and Org headings in comments of programs. |
| `lisp/button.el`                 | buttons, from Emacs. |
| `lisp/faces.el`                  | faces of links, which the files above need while the image is made. |
| `lisp/isearch-invisible.el`      | what opens and closes folds during a search, from Emacs. |
| `lisp/tutorial.el`, `lisp/tutorial-look.el` | the tutorial of Emacs, and its colours and ticked exercises. |
| `lisp/apropos.mon`               | Shared command/type/documentation result renderer, typed function/variable buttons, and Apropos navigation.                            |
| `lisp/progmodes/c-mode.mon`      | C major mode and multiline Tree-sitter highlight query.                                                                               |
| `lisp/progmodes/json-mode.mon`   | JSON major mode and Tree-sitter highlight query.                                                                                      |
| `lisp/progmodes/monad-mode.mon`  | Monad major mode and Tree-sitter highlight query.                                                                                     |
| `lisp/progmodes/python-mode.mon` | Python major mode and Tree-sitter highlight query.                                                                                    |
| `lisp/progmodes/rust-mode.mon`   | Rust major mode and Tree-sitter highlight query.                                                                                      |
| `lisp/progmodes/scheme-mode.mon` | Scheme major mode and Tree-sitter highlight query.                                                                                    |
| `lisp/progmodes/zig-mode.mon`    | Zig major mode and Tree-sitter highlight query.                                                                                       |

The compatibility inventory in `docs/module-compatibility.md` is intentionally more
conservative than this feature list: loading a module successfully does not prove every
Emacs edge case implemented by the similarly named package. Use that document and the
integration tests as the behavior ledger while extending a module.

### Info reader (`lisp/info.mon`)

`info` opens the Info directory for an empty manual name, or the `Top` node of the
named manual. `Info-find-file` resolves manual files; `Info-find-node` selects a
file/node pair. `Info-goto-node` accepts a current-manual node or a qualified
`(manual)node` reference and reads the minibuffer with completion over manual and
node names. `Info-menu` has completion over menu labels in the current node.
It also accepts unique case-insensitive menu-label prefixes.
Plain and gzip-compressed manuals are supported. `Info-url-for-node` expands
`Info-url-alist`; `Info-goto-node-web` opens its URL with `xdg-open`.
`Info-index` prefers a case-insensitive exact index entry before substring
matches. `Info-search` searches case-insensitively from point across the current
manual and wraps to the beginning; `Info-search-case-sensitively` performs the same
point-aware, wrapping search case-sensitively. `Info-final-node` starts at `Top`,
follows `Next` links, then descends through the last menu entries, avoiding cycles.
`Info-search-backward` searches case-insensitively toward the beginning and wraps
to the end. `Info-search-next` repeats the last query; an empty search reuses
the last query from `Info-search-history`.
Literal spaces in search regexps expand according to
`Info-search-whitespace-regexp`, including whitespace spanning line breaks.

| Info key | Command |
| --- | --- |
| `SPC`, `S-SPC`, `DEL` | `Info-scroll-up`, `Info-scroll-down`, `Info-scroll-down` |
| `RET` | Follow the reference or menu item at point |
| `f` | Choose a cross-reference in the current node with completion |
| `TAB`, `M-TAB`, `S-TAB` | `Info-next-reference`, `Info-prev-reference`, `Info-prev-reference` |
| `1`–`9` | Visit that numbered menu item |
| `[` , `]` | `Info-backward-node`, `Info-forward-node` |
| `<`, `>`, `t`, `T` | Top, final node, top, table of contents |
| `b`, `.` , `e` | Beginning, beginning, end of the Info buffer |
| `c`, `w` | Copy current qualified node name |
| `d`, `g`, `G`, `h`, `H` | Directory, goto node, open web node, tutorial, mode help |
| `i`, `I`, `,` | Index lookup, virtual index, next index match |
| `l`, `r`, `L` | Back, forward, and displayed history |
| `m`, `n`, `p`, `u`, `^` | Menu, next, previous, parent, parent |
| `q` | Kill the Info buffer and its window |
| `s`, `S` | Forward search, case-sensitive search |
| `C-s`, `C-r` | Incremental search forward/backward; traverses nodes when `Info-isearch-search` is non-nil |
| `?` | Info key summary |
| `M-n` | Clone the current Info buffer |

`C-h i` invokes `info`. `0` reports an undefined Info command.

Public commands and helpers: `Info-next`, `Info-prev`, `Info-up`,
`Info-forward-node`, `Info-backward-node`, `Info-history-back`,
`Info-history-forward`, `Info-history`, `Info-top-node`, `Info-final-node`,
`Info-scroll-up`, `Info-scroll-down`, `Info-next-reference`,
`Info-prev-reference`, `Info-follow-nearest-node`, `Info-follow-reference`
(completion by exact or unique prefix), `Info-menu`, `Info-nth-menu-item`,
`Info-index`, `Info-index-next`,
`Info-virtual-index`, `Info-toc`, `Info-clone-buffer`,
`Info-copy-current-node-name`, `Info-search-backward`, `Info-search-next`,
`Info-help`, and `Info-summary`.
`Info-forward-node` follows menu-first reading order and climbs parent links to
continue at the next sibling when the current node has no successor.
The `Info-toc-mode`, `Info-history-mode`, and `Info-virtual-index-mode` report
buffers have `RET` follow and `q` quit bindings.

Info options and state:

| Variable | Behavior |
| --- | --- |
| `Info-default-directory-list`, `Info-additional-directory-list`, `Info-directory-list` | Manual search paths; additional directories are searched after the active path. |
| `Info-url-alist` | Manual-to-web URL templates used by `Info-goto-node-web`. |
| `Info-fontify-visited-nodes`, `Info-fontify-maximum-menu-size` | Control visited-reference faces and the fontification size limit. |
| `Info-hide-note-references` | `t` displays “see” and hides inline `*Note` and menu targets; `hide` also hides the note tag; other non-nil values replace the note tag only. External manual filenames remain visible. Multiline reference shaping is not implemented. |
| `Info-search-whitespace-regexp` | Replaces literal spaces outside regexp character classes in Info searches; the default matches one or more whitespace characters. |
| `Info-search-history`, `Info-search-case-fold` | Track search query history and the most recent case-fold setting for repeated searches. |
| `Info-isearch-search` | When non-nil, case-insensitive incremental search updates the selected Info node across the manual and records one history transition on exit; when nil, matching is restricted to the current node. |
| `Info-mode-hook`, `Info-selection-hook` | Run on Info mode entry and node selection. |
| `Info-warn-on-index-alternatives-wrap` | Controls the wrap message from `Info-index-next`. |
| `Info-history-skip-intermediate-nodes` | When non-nil, backward traversal that descends through a previous node's menu omits that intermediate parent from history. |
| `Info-enable-active-nodes` | Active-node evaluation is intentionally disabled for safety. |
| `Info-documentlanguage` | Recorded customization only; upstream also documents it as unused. |
| `Info-use-header-line`, `Info-scroll-prefer-subnodes`, `Info-refill-paragraphs`, `Info-breadcrumbs-depth` | Declared but inactive; Glemax lacks the corresponding header-line, viewport, refill, or breadcrumb behavior. |

Faces: `info-node`, `info-title-1` through `info-title-4`, `info-menu-header`,
`info-menu-star`, `info-xref`, `info-xref-visited`, `info-header-xref`,
`info-header-node`, `info-index-match`, and `Info-quoted`.

This is a partial `info.el` port. Mouse events, toolbar/history menus, fixed
header-line links, goto-line-relative remapping, GNU's regexp-aware isearch
hooks, indirect subfile traversal, active nodes, and several presentation
customizations still need additional runtime support or implementation.

`find-library` searches `find-library-source-path` when non-nil and otherwise the
editor's `load-path`; it resolves `.mon` source files, while
`find-library-include-other-files` controls completion candidates. `find-function`
and `find-variable` use live source metadata with a regexp fallback when the source
file is known; `find-face-definition` searches `.mon` declarations. Function and
variable prompts complete from their respective live
symbol indexes. `find-function-noselect` and `find-variable-noselect` return an indexed
source buffer and position without changing the selected buffer or window. Native
host procedures retain their C registration file, registration line, and native
function name. `find-function-search-for-symbol` uses C Tree-sitter to visit the
implementation body when available, falling back to the registration site when the
source buffer has no C parse tree.
`find-function-search-for-symbol`, `find-function-noselect`, and
`find-function-library` follow a symbol's `definition-name` property before
searching or resolving source. Search uses an explicitly named library with
`find-function-regexp-alist`; templates use POSIX extended regular expressions and a
single `%s` symbol-name placeholder. `find-function-update-type-alist` installs a
per-symbol, per-definition-type template. The built-in patterns cover Monad
`define`/`defun`, variable declarations, `defface`, `defalias`, and `provide` forms;
if a configured declaration pattern misses, a generic top-level form search
recognizes calls that take the symbol as their second argument, even when source
comments or newlines separate the operator and name. Searches ignore comments and
strings and require candidates at the start of a form. Native file
search returns character positions (including after multibyte UTF-8 text), and face
lookup scans candidate source without opening nonmatching files as buffers.
`find-function-at-point` and `find-variable-at-point` use
`symbol-at-point`; `C-h M-f` and `C-h M-v` invoke them. `find-function-setup-keys`
enables `find-function-mode`, which accepts toggle, positive-enable, and
non-positive-disable calls; it temporarily installs its `C-x F/K/V/L` bindings and
restores prior global bindings when disabled. Its
`find-function-mode-lower-precedence` option leaves existing global bindings in place.
`find-function-on-key` resolves the overriding map first, then the current
buffer's major/minor keymap stack, then the global map. Parent-keymap
composition remains unsupported.
`find-function-regexp-alist` and symbol-specific type alists accept literal
regexp templates, symbols naming regexp variables, or one-argument search
procedures. Procedure matchers run in the candidate buffer and restore the
caller's buffer and point.
The native source scanners translate common Emacs regexp forms (`\\s-`,
`\\w`, `\\W`, and escaped groups/alternation/repetition) to POSIX ERE.
Syntax-table-dependent classes, word boundaries, and absolute-buffer anchors
are not implemented.
Face completion uses the registered face-name list. This is not a complete
`find-func.el` port: Glemax resolves loaded Monad module basenames and provided
features to their source paths, but does not expose Emacs's general `load-history`
or compiled-source mapping. Advice resolution, macro expansion, the full Emacs
regexp language, syntax-table-aware point reading, and parent-keymap composition
remain unimplemented. The host `defalias` accepts a symbol name and a named
procedure, binding the callable and recording its source-name link; arbitrary
indirect function-cell aliases are not supported. Definition-name properties
are followed as a bounded, cycle-checked chain.

## 23. Configuration and extension examples

### Define and bind a command

```scheme
(define (insert-timestamp)
  "Insert a simple timestamp marker at point."
  (interactive)
  (insert "[timestamp]"))

(keymap-global-set "C-c t" insert-timestamp)
```

### Define an editor option

```scheme
(define my-editor-option t
  "Non-false enables my local customization.")

(setq my-editor-option f)
```

### Work with buffers and windows

```scheme
(define here (current-buffer))
(define win  (selected-window))

(message "buffer=%s point=%d"
         (buffer-name here)
         (window-point win))

(set-window-point win 0)
```

### Create text styling

```scheme
(define start (point))
(insert "important")
(put-text-property start (point) 'face 'warning)
```

### Derive a mode

```scheme
(define-derived-mode demo-mode prog-mode "Demo"
  "Small derived mode implemented in the Monad editor image."
  (setq tab-width 2))
```

Exact helper availability continues to evolve, so extension authors should treat the shipped
`lisp/*.mon`, `init.mon`, and the integration tests as executable examples. When a
compatibility function is missing, add it to the shared editor surface with a regression
rather than hiding a one-off workaround in a mode.

## 24. Testing philosophy

A rewrite can look correct for months while accumulating invisible semantic drift. Glemax
uses multiple kinds of tests because no single oracle is sufficient. Native data-structure
tests prove C invariants; Monad integration tests prove the actual embedded runtime;
differential cases prove selected Emacs behavior; purity checks prove the migration
architecture; hot-path probes protect performance invariants; GUI tests cover frame/window
behavior that headless tests cannot.

### The test pyramid

- **Pure C tests:** completion core, debugger report formatting, mouse-wheel fractional
  behavior, and other dependency-minimal contracts.
- **Embedding tests:** host open/close, image load/eval, dynamic bindings, retained
  closures, diagnostics, and object-space behavior.
- **Monad source tests:** execute `.mon` programs under the real Glemax batch image.
- **Module integration tests:** load all shipped editor modules and exercise
  representative behaviors.
- **Theme tests:** load/apply the entire theme inventory.
- **Differential tests:** compare assertion/report output with GNU Emacs.
- **Purity tests:** prohibit Guile from production build/runtime/source paths and prohibit
  retired source extensions.
- **Hot-path probes:** guard reflection count, key lookup caching, modeline retention,
  timer deadlines, frame pacing, and validation-layer policy.
- **GUI tests:** frame/window and wheel behavior requiring the graphical stack.
- **Benchmark tests:** validate runner logic before timing and optionally require Monad to
  beat a selected baseline in scoped workloads.

## 25. Differential compatibility testing

The differential harness runs paired Glemax/Monad and GNU Emacs cases and compares labeled
results. GNU Emacs is the behavioral oracle for contracts where parity is the goal. This is
stronger than writing expected outputs from memory, especially for edge cases involving
markers, prefix arguments, word boundaries, or undo property restoration.

### Current differential case families

| Case              | Purpose                                                                                                        |
|-------------------|----------------------------------------------------------------------------------------------------------------|
| `smoke`           | Harness sanity and common editor primitives.                                                                   |
| `point`           | Point arithmetic, line boundaries, region mutation, mark, and empty-buffer behavior.                           |
| `words`           | Word/sexp/paragraph movement, case transforms, and transpose behavior.                                         |
| `prefix-arg`      | Universal/numeric prefix consumption and restoration.                                                          |
| `api-arity`       | Selected builtin callable signatures.                                                                          |
| `undo-utf8`       | Unicode edit/undo and character-vs-byte regressions.                                                           |
| `undo-properties` | Deleted text-property snapshot restoration.                                                                    |
| `markers`         | Moving markers and buffer-lifetime detachment.                                                                 |
| `completion`      | Exact/common prefix behavior, predicates, alists, programmed completion, UTF-8 boundaries, ASCII case folding. |
| `frames`          | Selected frame behavior.                                                                                       |
| `api-present`     | Report-only API surface census where appropriate.                                                              |
| `indexing`        | Report-only position-base survey documenting the deliberate 0-based difference.                                |

### Why some cases are report-only

A compatibility suite should not force the implementation to copy a behavior the project has
consciously rejected. Position indexing is the clearest example: Glemax uses 0-based
positions to match its rope/native coordinate model, while GNU Emacs user-visible positions
are 1-based. The runner records the difference instead of redefining success to mean
“silently pretend the architectures are identical.”

## 26. Purity and architecture gates

The migration is protected by tests whose purpose is architectural, not functional. A
fallback implementation might make functional tests green while undoing the central
achievement of the project. Purity gates make that impossible to do accidentally.

- `tests/build-purity.sh` checks the production build configuration.
- `tests/runtime-purity.sh` checks the linked runtime dependency surface.
- `tests/no-guile-build-config.sh` and `tests/no-guile-runtime.sh` provide focused
  migration guards.
- `tests/mon-source-purity.sh` rejects the legacy source extension and verifies the Monad
  loader path.
- `tests/monad-sdk-relink.sh` protects the expected Monad SDK linkage relationship.
- `tests/all-lisp-modules-monad.sh` requires the shipped library inventory to load in
  Monad.
- `tests/theme-source-inventory.sh` protects the theme source inventory.

The right way to extend these checks is to encode invariants that matter even when every
visible editor test still passes: no accidental second VM, no hidden reflection in a
per-frame path, no validation middleware in normal frame timing, no stale module extension,
and no renderer initialization in batch mode.

## 27. Performance architecture

Glemax does not treat “native” as a substitute for profiling. The code contains explicit
fast paths, caches, pools, and performance regression probes because a programmable editor
can easily reintroduce allocator or reflection work through seemingly harmless abstraction
layers.

### Hot-path strategies visible in the current tree

- Zero-allocation native dispatch for physical keys bound to native editor commands.
- Generation-validated keymap lookup and held-key repeat caches.
- Typed host mirrors / direct scalar addresses for frequently read language configuration.
- A small generic image binding cache with negative-miss caching and conservative
  invalidation.
- Borrowed pair access for read-only modeline traversal.
- Incremental newline indexing rather than full-rope line scans after ordinary edits.
- Window cursor/viewport geometry caches for adjacent movement and safe scrolling.
- Show-paren fast skips when ordinary text cannot change delimiter state.
- Pooled undo records and rope nodes.
- Visible-range/lazy-shift text properties.
- Tree-sitter incremental edits rather than unconditional reparsing.
- Deadline-based frame pacing that coalesces event wakeups instead of presenting on every
  repeat event.
- Host-backed timer deadline mutation so repeating timers do not rebuild the language list
  on every tick.
- Demand-driven documentation/reflection caches.

### Correctness before micro-optimization

Fast paths remain valuable only if their invalidation conditions are testable. The project
therefore couples optimizations with regression probes such as `keychord-hotpath.sh`,
`keychord-repeat-hotpath.sh`, `keychord-embedding-hotpath.sh`, `frame-config-hotpath.sh`,
`modeline-hotpath.sh`, and `gui-frame-pacing.sh`. This is the right pattern for a highly
dynamic editor: optimize a semantic path, then pin the assumptions that made the
optimization safe.

## 28. Benchmarks

`make bench` compares scoped operations across the Monad embedding, the former Guile-shaped
baseline, and GNU Emacs where an equivalent operation exists. The suite reports correctness
markers, repeated samples, median time per operation, noise, and a configurable speed gate.
The benchmark guide in `tests/bench/README.md` defines the methodology and boundaries.

### Latest checked-in benchmark snapshot

The checked-in JSON snapshot was produced 2026-10-06T00:40:36.222863+00:00 on
`Linux-7.1.11-arch1-1-x86_64-with-glibc2.44` with 16 logical CPUs, 7 measured repeats and 2
warm-up rounds. These numbers are evidence from one machine, not universal language
rankings.

| Case                    | Monad ns/op  | Guile ns/op  | Emacs ns/op  | Configured gate |
|-------------------------|--------------|--------------|--------------|-----------------|
| `binding-find`          | 63.6835      | 205.4205     | 118.0668     | ✓               |
| `cached-read`           | 0.6172       | 2.6976       | 44.9260      | ✓               |
| `cached-write`          | 0.7359       | 2.4226       | 61.3816      | ✓               |
| `call-retained`         | 18.5395      | 56.4988      | 51.6908      | ✓               |
| `call-named`            | 55.4168      | 198.8205     | 90.4115      | ✓               |
| `symbol-intern`         | 56.1016      | 154.2292     | 122.1997     | ✓               |
| `list-build-release`    | 4,722.3405   | 6,832.0005   | 9,902.6770   | ✓               |
| `list-walk`             | 515.7054     | 572.7552     | 3,083.0484   | ✓               |
| `string-create-release` | 35.4014      | 330.5326     | 120.2464     | ✓               |
| `completion-try`        | 256,636.1800 | 494,286.6733 | 404,628.2667 | ✓               |
| `completion-all`        | 167,284.7333 | 436,219.1833 | 211,203.9133 | ✓               |
| `completion-exact`      | 82,121.4200  | 452,551.4133 | 96,147.9767  | ✓               |
| `language-call`         | 1.4853       | 56.5444      | 72.3964      | ✓               |
| `language-nullary`      | 1.2413       | 50.4233      | 51.2995      | ✓               |

### How to read the numbers

- Compilation is excluded from the timed operation unless a benchmark explicitly says
  otherwise.
- The Guile completion backend is the historical Glemax C list adapter, not a claim about
  a Guile builtin.
- The Emacs backend uses byte-compiled benchmark functions for the relevant rows.
- Language-call rows compare a direct typed Monad pointer with a compiled Guile closure
  and a byte-compiled Elisp function; they are intentionally narrow.
- Passing a “faster than Guile” gate proves that workload on that machine/run, not global
  superiority across every task.
- Always inspect correctness/checksum status before celebrating timing results.

## 29. Build requirements and repository layout

The default development layout expects Glemax beside both MonadC and Obsidian. The Makefile
uses relative sibling paths unless `MONADC_ROOT` or `ENGINE_DIR` is overridden.

```text
workspace/
├── glemax/
│   ├── src/              # native editor implementation
│   ├── include/glemax/   # versioned public C ABI
│   ├── lisp/             # Monad editor library
│   ├── tests/            # correctness + performance suites
│   └── build/            # generated objects/results only
├── monadc/
│   └── build/lib/
│       ├── libmonad-compiler.a
│       ├── libmonad-embed.a
│       ├── libmonad-live.a
│       └── libmonad.a
└── obsidian/
    └── libobsidian.so
```

### Toolchain and libraries

The checked-in CI workflow on Ubuntu 24.04 is the most concrete dependency specification. It
installs a C build toolchain, CMake, pkg-config, mold, Vulkan/GLSL tooling, GLFW/X11,
Fontconfig/Freetype, Tree-sitter, cglm, meshoptimizer, LLVM/Clang, GMP, and headless GNU
Emacs; it also builds miniz, Obsidian, and MonadC before building Glemax.

- C compiler with C23 support (the Makefile currently uses GCC).
- `pkg-config` and Freetype development files.
- zlib development files, used for transparent `.gz` file reading.
- X11 and Fontconfig development libraries.
- Tree-sitter development library.
- LLVM/Clang development libraries and `llvm-config`.
- GMP, pthreads, and readline for the Monad toolchain/runtime link.
- Obsidian built as `libobsidian.so` or otherwise available through `ENGINE_DIR`.
- MonadC built with the compiler/embed/live/runtime static libraries expected under
  `MONADC_ROOT/build/lib`.
- GNU Emacs on `PATH` for the differential suite.
- mold is optional; the Makefile uses it automatically when available.

### CI reference bootstrap

```bash
# Obsidian
# CI clones https://github.com/laluxx/obsidian and installs it with `make install`.

# MonadC
# CI clones https://github.com/laluxx/monadc and runs:
./make deps
./make all

# Glemax
make
make test
```

For local development the Makefile prefers the in-tree sibling Obsidian build and embeds an
rpath to it, so a system-wide install is not required when `../obsidian/libobsidian.so`
exists. Follow each sibling project’s own build documentation when its bootstrap changes.

## 30. Build, run, test, sanitize, and benchmark

### Build

```bash
./make
```

### Run the GUI editor

```bash
./glemax
```

### Run the full headless test suite

```bash
./make test
```

`./make clean` removes the complete `build/` tree and both editor binaries.
The Python entry point forwards arbitrary GNU Make targets and options, so
existing Makefile workflows remain available through `./make TARGET ...` or
directly with `make TARGET ...`.

The main `test` target builds the editor, runs native unit tests, verifies the benchmark
runner, executes purity gates, loads the Monad runtime/module surface, exercises diagnostics
and persistence, checks hot paths, runs the theme/module inventories, and finally executes
the GNU Emacs differential harness.

### Run GUI-dependent tests

```bash
make test-gui
```

### Sanitizer build

```bash
make asan
```

### Sanitized completion/runtime test

```bash
make test-completion-sanitize
```

### Benchmarks

```bash
make bench

# Example tuning knobs:
BENCH_REPEAT=11 BENCH_WARMUP=3 make bench
BENCH_REQUIRE_FASTER_THAN= make bench
```

### Function/source census benchmark

```bash
make bench-functions
```

### Real GUI rendering benchmark

```bash
make bench-render
# Compare a later build against a captured result:
python3 tests/render/run.py --baseline /tmp/good-render.json
```

The rendering laboratory measures real full-frame p50/p95/p99 latency across
plain, character-fragmented face, dense property, mixed box/font, continuous-scroll,
and continuous-edit workloads.  Trace JSON also records self/inclusive time for
redisplay preparation, line geometry, display-property scans, `draw_buffer()`, and
property lookup so a frame regression can be attributed instead of guessed at.
Rendering is uncapped during the throughput run; otherwise frames are drawn only when
something changed.

The function benchmark inventories readable `.mon` files and only executes seeded,
dependency-planned safe fixtures. Its purpose is to separate “functions found in the source
tree” from “functions actually executed by the benchmark.”

## 31. Command-line reference

| Option                                            | Meaning                                                                                                                       |
|---------------------------------------------------|-------------------------------------------------------------------------------------------------------------------------------|
| `-e EXPR`, `--eval EXPR`, `--eval=EXPR`           | Evaluate an expression. In GUI mode it runs after startup; in batch mode it participates in the left-to-right batch pipeline. |
| `-l FILE`, `--load FILE`, `--load=FILE`           | Load a Monad source file; relative names can use `-L` directories.                                                            |
| `-f FUNC`, `--funcall FUNC`                       | Call a named function as a command in batch mode.                                                                             |
| `--insert FILE`                                   | Insert file contents at point in the current batch editor state.                                                              |
| `--visit FILE`, `--file FILE`, `--find-file FILE` | Visit a file; positional file arguments use the same operation.                                                               |
| `-L DIR`, `--directory DIR`, `--directory=DIR`    | Prepend a directory to the load path.                                                                                         |
| `--kill`                                          | Stop processing queued operations and exit.                                                                                   |
| `--batch`                                         | Run without display/GPU/window initialization and exit after the pipeline.                                                    |
| `--profile[=FILE]`                                | Profile from process startup; write scoped timings, sampled Monad call stacks, arena allocation bytes, wall/user/system time, and peak RSS at exit. Default file: `glemax-profile.trace`. |
| `--script FILE` / `--script=FILE`                 | Enter batch/script mode, execute FILE, and expose remaining arguments through the script argv surface.                        |
| `-h`, `--help`                                    | Print command-line help.                                                                                                      |
| `--version`                                       | Print the current version string.                                                                                             |

### Accepted compatibility/no-op style flags

The parser currently accepts several common Emacs invocation flags such as `-q`,
`--no-init-file`, `--no-site-file`, `-Q`, `--quick`, `--no-splash`, `--no-x-resources`,
`-nw`, `--no-window-system`, and `--terminal` so scripts can be less fragile across editors.
Their exact effects are intentionally narrower than a promise to implement the whole GNU
Emacs command-line contract.

## 32. Environment variables

| Variable                             | Use                                                                                  |
|--------------------------------------|--------------------------------------------------------------------------------------|
| `GLEMAX_DISABLE_MONAD_CORE`           | Set to `1` to skip Monad core modules, shipped `.mon` libraries, and user init; default loads the full Lisp environment. |
| `GLEMAX_BATCH_MODULES`               | Controls batch-module loading/materialization behavior in the Monad image loader.    |
| `GLEMAX_MODULE_TIMINGS`              | Enables module-load timing diagnostics.                                              |
| `GLEMAX_PROFILE_FRAME_CONFIG`        | Enables frame/config hot-path profiling/reflection evidence.                         |
| `GLEMAX_PROFILE_FUNCTION_COMPLETION` | Enables function-completion profiling instrumentation.                               |
| `GLEMAX_PROFILE_VARIABLE_COMPLETION` | Reports cold-cache rebuild phases and warm `C-h v` candidate-cache latency.           |
| `GLEMAX_PROFILE_COMPLETION_RENDER`   | Breaks live Vertico render latency into candidate matching, callback, annotation lookup/value formatting/documentation, and layout phases. |
| `GLEMAX_PROFILE_KEY_HOTPATH`         | Enables physical key/input hot-path profiling evidence in GUI and batch runs.        |
| `GLEMAX_PROFILE_KEY_EVENTS`          | With key profiling enabled, prints per-key command, pre-dispatch, post-dispatch, and total timings. |
| `GLEMAX_PROFILE_STARTUP`             | Prints monotonic timings for Monad host/image boot, Obsidian window creation, and editor Lisp initialization. |
| `MONAD_PROFILE_REPL_BOOT`            | Breaks live REPL initialization down into evaluator setup and each implicit prelude import. |
| `GLEMAX_MODULE_TIMINGS`              | Prints each module-load duration; `GLEMAX_MODULE_FORM_TIMINGS` also reports per-form line and duration. |
| `GLEMAX_TRACE`                       | Enables trace instrumentation; `--profile` enables it before editor/runtime boot.     |
| `GLEMAX_TRACE_FILE`                  | Selects the human-readable trace output path.                                         |
| `GLEMAX_TRACE_JSON`                  | Writes machine-readable frame p50/p95/p99/worst latency statistics.                  |
| `GLEMAX_MAX_FPS`                     | Draw all the time at this rate; unset means only when something changed.              |
| `GLEMAX_CONTINUOUS_REDRAW`           | Draw all the time and as fast as possible, to measure throughput.                     |
| `GLEMAX_TRACE_COMPILER`              | Report every expression that starts the Monad compiler, not only the first.           |
| `GLEMAX_TIMER_HZ`                    | Overrides the GUI timer-dispatch cadence (default 100 Hz).                            |
| `HOME`                               | Used to resolve user configuration/load locations.                                   |
| `MONADC_ROOT` (Make variable)        | Overrides the default `../monadc` sibling location at build time.                    |
| `ENGINE_DIR` (Make variable)         | Overrides the default `../obsidian` sibling location at build time.                  |
| `GLEMAX_BIN` (Make variable)         | Selects the Glemax executable used by test targets.                                  |
| `EMACS_BIN` (test environment)       | Can select the GNU Emacs executable used by the differential runner where supported. |

`--profile` starts CPU sampling and Monad-arena allocation accounting before
Monad/editor initialization. The report includes process wall time, user/system
CPU time, Linux peak resident memory, native instrumented scope timings,
sampled Monad function stacks, and arena bytes attributed to active Monad
frames. Pass `--profile=/path/to/report` to choose the output file. Native C
frames, inline assembly, and `malloc` allocations outside Monad arenas are not
attributed by these current samplers.

The interactive profiler is `profiler.el` of Emacs: `profiler-start` with `cpu`, `mem` or
`cpu+mem`, `profiler-stop`, `profiler-report`, `profiler-find-profile` and
`profiler-compare-profile`. In the report `n`/`p` move, `TAB`/`RET` expand or collapse a
call, `f` visits a function, `d` describes it, `C`/`B` show the call tree or the reversed
one, `A`/`D` sort, `=` compares, `C-x C-w` saves and `q` closes. A profile that nobody has
looked at is written to `profiler-save-file` (`glemax-profile.mon`) on exit; set
`profiler-save-on-exit` to nil against that. The memory profiler counts the bytes of Lisp
objects and of Monad arenas, not all of `malloc`. The samplers keep at most 2,048 distinct
stacks of up to 24 frames.
The startup `--profile` trace remains a separate early-boot report at
`glemax-profile.trace` (or its explicit `FILE`) and includes whole-process timing
and peak RSS unavailable to the later interactive profiler.
Open that text report in Monad with `M-x profiler-startup-report`; the
`startup-profile-report-mode` buffer is read-only, with `n`/`p` line navigation
and `q` to close it. For native CPU attribution, collect Linux perf samples
while keeping the editor itself inside a no-swap memory cgroup:

```sh
perf stat -d -e task-clock,cycles,instructions,page-faults,context-switches -- \
  systemd-run --user --scope --property=MemoryMax=900M \
  --property=MemorySwapMax=0 ./glemax --batch --profile=/tmp/glemax-startup.trace
perf record -o /tmp/glemax-startup.perf.data -F 99 \
  --call-graph dwarf,4096 -- \
  systemd-run --user --scope --property=MemoryMax=900M \
  --property=MemorySwapMax=0 ./glemax --batch
perf report --stdio --no-children --sort symbol,dso \
  -i /tmp/glemax-startup.perf.data
```

`perf` runs outside the memory-limited scope so it can flush samples if Glemax
hits the cap. A killed target may not write its `--profile` report; `perf
record` still produces a native call-stack profile.

Profiling variables are diagnostic interfaces, not user configuration APIs. Tests should
protect their semantics when a script depends on a specific counter or output marker.

## 33. Compatibility policy and intentional differences

The project’s strongest compatibility principle is simple: behavior should be measured
against GNU Emacs when parity is intended, but architecture should not be distorted to hide
deliberate differences. This README therefore avoids the old “100% compatible” language.

### 0-based positions

The most important deliberate difference is position indexing. Glemax positions are 0-based
because that aligns naturally with rope/native offsets. GNU Emacs user-visible buffer
positions are 1-based. The differential `indexing` case records this as a survey instead of
failing the suite. Ported code that assumes `(= (point) 1)` means beginning of buffer must
be adapted.

### Predicate and mutator naming

Some compatibility names use Lisp/Scheme-family punctuation rather than canonical Elisp
spellings — for example `bob?`/`eob?`/`bol?`/`eol?`, and selected setters with `!`. The
project can later decide where aliases improve source compatibility without compromising the
primary Monad naming model.

### API coverage is evolving

The repository contains an API presence survey and a module compatibility ledger because the
surface is still expanding. Historical reports in `tests/README.md` should not be treated as
permanently current lists — functions continue to be implemented — so use the current tests
and source as the authority for a specific symbol.

### Elisp source compatibility

Lisp-shaped Monad is not yet a full Elisp reader/evaluator. The current macro transformer
work is the architectural path toward hosting Elisp-like forms in one compiler/runtime, but
third-party package compatibility requires semantic work well beyond parenthesized syntax.

### Bug compatibility

When a behavior is intentionally Emacs-compatible, the real Emacs executable is the
reference. If a strange edge case is observable and relied upon, reproduce it or make the
difference explicit. Do not “improve” compatibility silently and do not move a failing
assertion into report-only status merely to make CI green.

## 34. Source-tree tour

Native C sources live under `src/` and are organized by editor concern; public versioned headers live under `include/glemax/`. The following map is a
maintainer’s guide rather than a promise that every private symbol is stable API.

| File                | Lines | Primary responsibility                                                                                                                                            |
|---------------------|-------|-------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `src/buffer.c`          | 2,613 | Buffer lifecycle, buffer lists, locals, navigation helpers, caches, and language/editor buffer behavior.                                                          |
| `src/buffer_edit.c`     | 418   | Canonical text mutation transactions and propagation into markers, undo, properties, syntax, windows, and caches.                                                 |
| `src/completion.c`      | 152   | Pure object-space completion engine.                                                                                                                              |
| `src/debugger_report.c` | 189   | Pure debugger/diagnostic report formatting.                                                                                                                       |
| `src/edit.c`            | 3,925 | Large native editing command implementation: movement, insertion/deletion, kill/yank, transposition, and related behavior.                                        |
| `src/faces.c`           | 1,634 | Face registry, attributes, face-related language bindings, styling state, and face shader integration.                                                            |
| `src/fileio.c`          | 284   | File reading/writing and visited-file persistence; save path uses temp-file + fsync + rename semantics.                                                           |
| `src/frame.c`           | 609   | Native frame lifecycle, live frame ring, selection/cycling, and frame-local window-manager ownership.                                                             |
| `src/fringe.c`          | 751   | Fringe bitmap registry and rendering of continuation/truncation/empty-line/editor indicators.                                                                     |
| `src/glemax.c`          | 25    | Core editor/render glue shared by main loop and nested interaction.                                                                                               |
| `src/lisp.c`            | 8,382 | Primary editor-language binding surface, command/variable registration, startup library loading, keymaps, help-facing primitives, and compatibility glue.         |
| `src/lisp_compat.c`     | 894   | Compatibility primitives and Lisp-shaped utility surface kept separate from core editor bindings.                                                                 |
| `src/lispcore.c`        | 1,991 | Monad object-space façade, global environment, reader/printing/ports, errors, loaded-module cache, host boot/shutdown, and persistent image entry points.         |
| `src/main.c`            | 1,951 | CLI parsing, batch pipeline, GUI boot, event loop, frame pacing, timer cadence, startup and shutdown orchestration.                                               |
| `src/marker.c`          | 265   | Moving marker implementation and buffer-lifetime handling.                                                                                                        |
| `src/minibuf.c`         | 3,202 | Minibuffer recursive interaction, completion UI, history, messages/echo area, and help-facing reads.                                                              |
| `src/source_index.c`    | 924   | Where functions, variables, and faces are defined and used in the Lisp and C sources, for help and `find-function`. |
| `src/modeline.c`        | 382   | Mode-line formatting, rendering inputs, and FPS/status constructs.                                                                                                |
| `src/monad_editor.c`    | 46    | First editor-owned command slice published into the Monad object space.                                                                                           |
| `src/monad_eval.c`      | 11    | Interactive eval-and-print path routed through the persistent Monad image.                                                                                        |
| `src/monad_host.c`      | 243   | Low-level Monad embedding host lifecycle and object-space/runtime setup.                                                                                          |
| `src/monad_image.c`     | 1,252 | Persistent live evaluator, value conversion, primitive publication, closure wrapping, reflection caches, module loader, diagnostics, and typed fast-path queries. |
| `src/paren.c`           | 509   | Native parenthesis scanner/highlight support used by show-paren.                                                                                                  |
| `src/textprop.c`        | 1,440 | Unified sorted text-property span store, visible-range updates, lazy shifting, and property operations.                                                           |
| `src/theme.c`           | 1,098 | Theme loading/application and theme-facing editor bindings.                                                                                                       |
| `src/trace.c`           | 158   | Low-dependency tracing/profiling support.                                                                                                                         |
| `src/treesit.c`         | 1,026 | Tree-sitter parser loading, buffer syntax state, incremental edits, queries, and highlight span generation.                                                       |
| `src/undo.c`            | 1,096 | Undo record storage, grouping, text/property snapshots, and pooled record reuse.                                                                                  |
| `src/util.c`            | 27    | Small dependency-free helpers shared by otherwise unrelated subsystems.                                                                                           |
| `src/wm.c`              | 2,641 | Binary split-tree window manager, selection, geometry, scrolling, split/delete/balance operations.                                                                |
| `src/x11_colors.c`      | 773   | Named X11 color table/lookup support.                                                                                                                             |
| `src/rope.h`            | 1,269 | Header-only UTF-8 red-black rope implementation, iterators, splits/concat, line queries, and node pooling.                                                        |

### Important headers

| Header              | Role                                                       |
|---------------------|------------------------------------------------------------|
| `src/buffer.h`          | Buffer structure and public buffer/editor state API.       |
| `src/buffer_edit.h`     | Canonical mutation transaction API.                        |
| `src/completion.h`      | Pure completion API and ownership contract.                |
| `src/debugger_report.h` | Pure debugger report interface.                            |
| `src/faces.h`           | Face identifiers/attributes and face API.                  |
| `src/fileio.h`          | File I/O helpers and atomic save contract.                 |
| `src/frame.h`           | Multiple native frames and frame ring API.                 |
| `src/fringe.h`          | Fringe bitmap/render API.                                  |
| `src/lisp.h`            | Public editor language façade and ownership rules.         |
| `src/lisp_internal.h`   | Private object-space reader/printing/error/port substrate. |
| `src/marker.h`          | Moving marker API.                                         |
| `src/minibuf.h`         | Minibuffer, message, completion and echo-area interface.   |
| `src/modeline.h`        | Mode-line API.                                             |
| `src/monad_editor.h`    | Editor commands published into Monad.                      |
| `src/monad_host.h`      | Low-level Monad host wrapper.                              |
| `src/monad_image.h`     | Persistent image and boundary APIs.                        |
| `src/mouse_wheel.h`     | Fractional wheel accumulation helper.                      |
| `src/paren.h`           | Native show-paren interface.                               |
| `src/rope.h`            | UTF-8 rope API and implementation.                         |
| `src/textprop.h`        | Unified text-property store design/API.                    |
| `src/theme.h`           | Theme loading/application API.                             |
| `src/trace.h`           | Trace/profiling interface.                                 |
| `src/treesit.h`         | Tree-sitter integration API.                               |
| `src/undo.h`            | Undo state and transaction API.                            |
| `src/util.h`            | Shared utility helpers.                                    |
| `src/wm.h`              | Window tree structures/API.                                |
| `src/x11_colors.h`      | X11 named-color lookup API.                                |

## 35. Development workflow

A good Glemax change should preserve three kinds of evidence: semantic evidence,
architecture evidence, and performance evidence when the changed path is hot. This makes
code review much easier than relying on “it feels right in the GUI.”

### Suggested workflow for compatibility work

1. Identify the observable Emacs contract and reproduce it in GNU Emacs with the smallest
   possible case.
2. Add or extend a paired differential case when parity is the goal.
3. Implement the behavior in the lowest appropriate layer: editor C core, host boundary,
   or Monad library.
4. Run the focused case under `glemax --batch` until diagnostics are clean.
5. Run the paired differential harness.
6. Run module/integration tests that exercise the same subsystem.
7. Run `make test` before merging.

### Suggested workflow for embedding changes

1. Write the ownership/lifetime invariant before changing the bridge.
2. Add a focused `monad-host`, `monad-image`, or retained-closure regression.
3. Verify error/diagnostic behavior as well as successful evaluation.
4. Run purity tests to ensure the fix did not introduce a fallback runtime.
5. If the change touches a key/frame/timer path, run the corresponding hot-path probe.
6. Run the public Monad embedding tests in the MonadC repository when the API itself
   changes.

### Suggested workflow for performance changes

1. Capture a workload and a semantic checksum first.
2. Measure before optimizing.
3. Make invalidation/ownership assumptions explicit in code.
4. Add a regression that detects accidental return of the expensive path when practical.
5. Measure again with multiple samples and inspect variance.
6. Avoid presenting one local microbenchmark as a universal speed claim.

## 36. Roadmap

`etc/TODO.org` is the detailed working ledger. The following themes summarize the direction
without copying statuses that can become stale between commits.

### Language and embedding

- Continue shrinking migration-era compatibility naming and make the Monad-native API the
  clearest path.
- Finish structured debugger reports and navigable traces across compiler/runtime/editor
  failures.
- Strengthen callback recursion/error quarantine and retained-value lifetime proofs.
- Expand input-port behavior and compatibility where editor libraries need richer stream
  semantics.
- Push more compiler-owned configuration values through typed stable APIs instead of
  reflection.
- Continue the theoretical/frontend work required to host a deeper Emacs-Lisp-compatible
  language surface through Monad syntax transformations.

### Editor compatibility

- Expand differential coverage for editing primitives, search, fill/indent behavior,
  history, frames, and recursive interaction.
- Decide intentionally which canonical Elisp names receive aliases and which Monad-native
  names remain primary.
- Improve module behavior from “loads and core scenario works” toward broader
  package-level compatibility contracts.
- Extend Dired, isearch, savehist, which-key, and minor/derived-mode behavior where the
  compatibility ledger still records gaps.

### Rendering and interaction

- Continue multi-frame correctness and minibuffer layout work.
- Improve fringe/line-number/editor chrome behavior while preserving GPU batching.
- Expand face shader/event tooling without making dynamic visual effects part of ordinary
  text latency.
- Keep frame pacing event-aware so input throughput and presentation cadence remain
  separate concerns.

### Correctness and scale

- Increase randomized/fuzz coverage of the rope, markers, edit transactions, and
  whole-tree language functions.
- Strengthen OOM/error-path handling and memory-safety instrumentation.
- Test larger files and larger property/query populations so asymptotic assumptions remain
  visible.
- Continue sanitizer and validation policy work without making diagnostics alter
  production timing by default.

## 37. Design principles

### One dynamic runtime

Do not solve compatibility by quietly embedding a second language implementation. If a
missing semantic is needed, teach the Monad frontend/runtime/host surface to express it and
cover the result with a regression.

### Editor state has an owner

Every mutable concept should have one authoritative representation. The rope owns text; the
canonical edit path propagates mutations; the frame owns its window tree; the Monad image
owns live language definitions; caches accelerate those owners but do not become shadow
sources of truth.

### Compatibility is observable behavior

Names and screenshots are not enough. Prefix consumption, marker movement, properties
through kill/yank, completion predicates, error timing, and buffer-lifetime behavior are
part of the editor contract. Differential tests are preferred when GNU Emacs is the intended
oracle.

### Performance contracts deserve tests

A dynamic editor can regress from one hidden reflection call or one allocator in the wrong
loop. When an optimization depends on a stable invariant, make the invariant measurable and
protect it with a focused probe.

### Batch mode is a product surface

Headless execution should remain renderer-free, deterministic, and useful for automation. Do
not require a display server or GPU just to evaluate editor-language code or run
compatibility tests.

### Document uncertainty

State-of-the-art documentation is not documentation that sounds the most confident. It is
documentation that clearly distinguishes current mechanism, tested contract, design goal,
known difference, and future work.

## 38. FAQ

### Is Glemax still using Guile?

Not in the production evaluator/runtime/object-space path. The default build links Monad
directly and purity tests reject a production `libguile` dependency. Guile may still be used
as an explicit historical benchmark baseline.

### Does Glemax run Emacs Lisp packages unchanged?

Not generally. The current editor language is Monad with a Lisp-shaped surface and an
Emacs-oriented compatibility API. The syntax-transformer architecture is a foundation for
deeper Elisp compatibility, not a claim that the entire Elisp language/package ecosystem is
already hosted.

### Why keep parenthesized syntax if the runtime is Monad?

Because syntax and runtime are separate concerns. Lisp syntax is ergonomic for editor
configuration and provides a natural compatibility surface, while Monad supplies the
compiler/runtime/object-space semantics.

### What replaced Guile objects on the C side?

The editor Lisp façade uses reference-counted `monad_value_t` values from the Monad
embedding object space, with host references for native mutable resources.

### Is there one Monad evaluator per buffer?

No. The editor owns one persistent Monad image for the session. Buffers are native editor
objects and buffer-local variables/state are represented through the editor/runtime boundary
as needed.

### Why not evaluate every key binding dynamically?

Arbitrary Monad closures do use the protected dynamic path. Native editor commands also have
a direct native action for the physical key loop, while retaining the canonical dynamic
procedure for identity, help, hooks, and `M-x`.

### Does batch mode initialize Vulkan?

It is designed not to. `--batch`/`--script` take a renderer-free path; CI’s differential
suite is explicitly documented as headless.

### What is the position base?

Glemax currently uses 0-based positions. GNU Emacs uses 1-based user-visible positions. This
is deliberate and recorded by a report-only differential case.

### How are large files stored?

Text is stored in a UTF-8-aware red-black rope with subtree weights and logarithmic
navigation/edit operations, plus incremental editor caches above it.

### How is syntax highlighting implemented?

Tree-sitter maintains buffer syntax state; major-mode modules provide highlight queries;
results become text-property/face spans consumed by the renderer.

### Are themes written in C?

The theme files in this checkout are Monad modules under `etc/themes` and are exercised by
theme inventory/application tests.

### Where should a new editor feature live?

Put state and primitive mechanics in the native subsystem that owns them, publish a narrow
editor capability to Monad, and write higher-level policy/mode behavior in `.mon` when it
benefits from dynamic composition.

### Where should a compatibility macro live?

Prefer Monad’s syntax transformer system so the construct is part of the single
compiler/runtime world. Avoid resurrecting a second macro evaluator.

### How do I know a performance optimization is safe?

State the semantic invariant, add a correctness test, then add a focused hot-path regression
or benchmark if the invariant is performance-critical.

### Why does the README avoid “100% Emacs compatible”?

Because the repository itself documents intentional differences and incomplete surfaces. The
project is more credible when measured compatibility is described precisely.

### What should I run before a pull request?

At minimum `make test`; run `make test-gui` for GUI/frame/wheel changes and
sanitizer/benchmark targets when the affected subsystem warrants them.

### Is there a garbage collector in the editor Lisp façade?

No. `lisp.h` explicitly documents a reference-counted Monad object space for these C-facing
values. Native mutable resources use host references and their own lifetimes.

### Can definitions made by interactive eval affect later callbacks?

Yes. They are installed in the same persistent image used by later evals, module loads,
callbacks, and command dispatch.

### Why are there still functions with “scheme” in an internal name?

Those are migration-era identifiers. The architectural tests check runtime/build/source
dependencies, not every historical English word. Renaming them is cleanup, not evidence of a
second VM.

### Where is the most detailed implementation roadmap?

`etc/TODO.org` is the active engineering ledger; this README summarizes stable architecture
and major directions.

## 39. Glossary

| Term                       | Meaning                                                                                                                                              |
|----------------------------|------------------------------------------------------------------------------------------------------------------------------------------------------|
| **Batch image**            | The renderer-free Glemax process/image used by `--batch` or `--script`; it still boots the language/editor substrate needed for scripted operations. |
| **Boundary value**         | A value retained/converted so it can safely cross between the Monad live runtime and the editor object space.                                        |
| **Canonical edit**         | The native mutation path that updates text and every dependent editor structure as one transaction.                                                  |
| **Command**                | A callable procedure with interactive metadata and editor dispatch semantics.                                                                        |
| **Differential test**      | A paired test that observes the same contract in Glemax and GNU Emacs and compares labeled results.                                                  |
| **Editor object space**    | The reference-counted Monad embedding space used by the C Lisp façade.                                                                               |
| **Face**                   | A named collection of visual text attributes, potentially including shader behavior.                                                                 |
| **Foreign/host reference** | An object-space value that preserves identity/lifetime for a native mutable resource.                                                                |
| **Frame**                  | A top-level native editor window, owning one Obsidian window and its own window tree/minibuffer.                                                     |
| **Hot path**               | Code executed at event/frame frequency where allocation, reflection, or linear scans can create visible latency.                                     |
| **Live evaluator**         | Monad evaluator retained for the whole editor session so definitions and closures persist.                                                           |
| **Monad image**            | Glemax’s wrapper around the persistent live evaluator plus published primitives, caches, retained boundary values, and reflection/docs state.        |
| **Object identity**        | The guarantee that repeated wrapping of the same native editor resource can still denote the same logical object.                                    |
| **Obsidian**               | The sibling GPU/rendering engine used by Glemax for native graphical windows and drawing.                                                            |
| **Prefix argument**        | Interactive numeric/universal argument state consumed by Emacs-style commands.                                                                       |
| **Purity gate**            | A test whose purpose is to protect architecture, e.g. proving production does not depend on Guile.                                                   |
| **Rope**                   | The balanced UTF-8 text storage tree used by each buffer.                                                                                            |
| **Syntax transformer**     | A Monad compile-time `Syntax -> Syntax` function used to implement derived Lisp-style forms/macros.                                                  |
| **Text property**          | Metadata attached to a character range, including faces and other editor semantics.                                                                  |
| **Window**                 | A view onto a buffer inside a frame; windows form a binary split tree.                                                                               |

## Appendix A. Monad module inventory

The following inventory is generated from the current checkout. “Definitions” is a lexical
source index, not a public-API stability guarantee; it is included to make the size and
shape of the shipped dynamic library visible.

### `lisp/derived.mon`

Buffer-local major-mode metadata plus the `define-derived-mode` syntax transformer.

- **Source size:** 58 lines
- **Function-like definitions indexed:** 3
- **Variable/value definitions indexed:** 2
- **Function names:** `syntax-quote`, `fundamental-mode--root`, `define-derived-mode`
- **Value names:** `major-mode`, `mode-name`

### `lisp/dired.mon`

Directory listing mode with file and directory navigation, mark/flag state retained
across refresh, reversible detail hiding through text invisibility, type faces, copy/move/delete/permission
operations, link/touch/compress/print/external-open commands, and synchronous or
asynchronous shell commands. Shell arguments are quoted; command exit status is
collected through a process pipe rather than passing dynamically built strings to
`system`.

Key bindings include `!` (shell command on marked files), `&` (async shell command),
`(` (`dired-hide-details-mode`, toggling metadata invisibility without changing
the listing text), `i` (insert a directory listing), `m`/`u`/`d` (mark,
unmark, flag deletion), `x` (execute flagged deletions), `D` (delete after
confirmation), `C`/`R` (copy/rename), `M` (chmod), `G`/`O` (group/owner),
`H`/`S` (hard/symbolic link), `T` (touch), `Z` (compress/decompress), `P` (print),
`s` (toggle time sort), and `g` (refresh).
`C-x C-j` opens the current file's containing directory in Dired; `q` returns
to the originating live buffer while keeping the Dired listing reusable.

This is a Glemax-native Dired implementation, not a verbatim execution of Emacs'
5,600-line `dired.el`; Emacs-only integrations such as `wdired`, `dired-aux`,
`image-dired`, and EPA-specific behavior are not provided by this module.

- **Value names:** `dired-listing-switches`, `dired-auto-revert-buffer`, `dired-kill-when-opening-new-dired-buffer`, `dired-dwim-target`, `dired-recursive-deletes`, `dired-recursive-copies`, `dired-copy-preserve-time`, `dired-use-ls-dired`, `dired-hide-details-mode--enabled`, `dired-directory`, `dired-subdirectories`, `dired-marked-files`, `dired-flagged-files`, `dired-mode-map`

The command is named `dired-hide-details-mode`, matching Emacs. Its buffer-local
state uses `dired-hide-details-mode--enabled` because Monad currently cannot
safely bind a variable and procedure under the same symbol.

`dired-auto-revert-mode` (on in `init.mon`) keeps listings up to date: the kernel
reports changes in the listed directories (`src/file_watch.c`), and point, marks and
scrolling stay where they were. `dired-revert` keeps them too, and drops the marks of
files that are gone. In `init.mon`, `r` runs the file at point: an executable by
itself, a script by its `#!` line, a Makefile with make; the output goes to `*run: FILE*`.

`create-missing-directories` (off by default, on in `init.mon`) makes saving a file
create the directories it is in.

### `lisp/ewm.mon`

A port of ewm.el with the workspaces it takes from eyebrowse; `global-ewm-mode` is on in
`init.mon`. `M-j`/`M-k` go to the next/previous window, `M-h`/`M-l` move the edge between
windows left/right (or up/down), and with a single window these split it; the new window
shows the header of a C file. `M-J`/`M-K` swap windows, `M-q` deletes one, `M-SPC` toggles
a single window (then `M-j`/`M-k` go through the buffers of the others), `M-1` to `M-9`
choose a workspace and `M-TAB` goes back to the last one. `tests/ewm.mon` checks these.

### `lisp/diredfl.mon`

Diredfl adds 25 Emacs-style faces to long Dired listings: file/directory names,
ordinary and compressed suffixes, ignored files, permissions, dates and times,
inode/link-count/size numbers, symbolic links, executable tags (`-F`), and
mark/deletion indicators.  `diredfl-mode` is registered as a buffer-local minor
mode and toggles fontification in the current Dired buffer;
`diredfl-global-mode` applies it to existing and future Dired buffers.  Global
mode is opt-in; `init.mon` turns it on.  `diredfl-compressed-extensions` controls the compressed suffix
set, and `diredfl-ignore-compressed-flag` chooses between the ignored-file and
compressed-file-name faces.  `dired-omit-extensions` (or
`completion-ignored-extensions` when the former is unbound) supplies additional
ignored suffixes.

Glemax applies the same visible rules directly to buffer text properties and
removes only Diredfl-owned faces when the mode is disabled. Face declarations
are installed through the native face-definition primitive, so the renderer
receives the declared foreground/background attributes as well as the text
properties. It does not depend on Emacs `font-lock` internals. The autofile
bookmark faces are defined for compatibility; no autofile bookmark provider
currently exists.

### `lisp/face-remap.mon`

Relative and base face remaps are buffer-local, composable, removable by cookies,
and resolved by the native renderer for face symbols and supported attribute
plists. `face-attribute-relative-p` and `face-remap-order` prioritize supported
relative attributes. `buffer-face-mode`
accepts a face symbol or one attribute plist; `variable-pitch-mode` uses that
path. An explicit single `nil` base suppresses the base face, while calling
`face-remap-set-base` without specs restores it. `text-scale-mode` tracks buffer
zoom state, and
`global-text-scale-adjust` changes the global default face's absolute height.
Aggregate face composition, font/fontset attributes, indirect-buffer cloning,
pinch events, display-derived scale bounds, variable watchers, and frame
resizing are not available in the current backend. `buffer-face-set` accepts
programmatic face specs but does not prompt interactively for a face name.

### `lisp/hl-todo.mon`

`hl-todo-mode` highlights configured TODO/FIXME/NOTE-style keywords only inside
Tree-sitter comment nodes.  String literals and ordinary code are not considered
comments.  The mode refreshes its owned highlighting after edits, preserves unrelated
text faces when disabled, and provides next/previous navigation, an occurrence listing,
and comment-aware insertion.  `global-hl-todo-mode` applies the mode to eligible
buffers already open and to future programming buffers through Glemax's programming
mode setup.  Comment insertion is available for the shipped C/JSON/Rust/Zig, Python,
Scheme, and Monad modes; unknown comment syntax is rejected instead of guessed.
`hl-todo-keyword-faces` controls keyword colors/faces.  Emacs' `hl-todo-rgrep` and
Flymake backend are not ported because this editor currently has no grep or Flymake
diagnostic API.

### `lisp/files.mon`

Automatic mode selection and find-file hook plumbing.

- **Source size:** 54 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `set-auto-mode`
- **Value names:** `auto-mode-alist`, `find-file-hook`

### `lisp/frames.mon`

Language-level wrappers around native frame operations.

- **Source size:** 37 lines
- **Function-like definitions indexed:** 5
- **Variable/value definitions indexed:** 0
- **Function names:** `switch-to-buffer-other-frame`, `find-file-other-frame`, `find-file-read-only-other-frame`, `display-buffer-other-frame`, `dired-other-frame`

### `lisp/isearch.mon`

Incremental search state machine, overlay state, wrapping state, and isearch keymap.

- **Source size:** 314 lines
- **Function-like definitions indexed:** 21
- **Variable/value definitions indexed:** 15
- **Function names:** `isearch-prompt-string`, `isearch-update-message`, `isearch-get-text`, `isearch-find-forward`, `isearch-find-backward`, `isearch-longest-match-prefix`, `isearch-clear-highlight`, `isearch-highlight`, `isearch-apply-match`, `isearch-try-wrap`, `isearch-update`, `isearch-repeat`, `isearch-start`, `isearch-exit`, `isearch-abort`, `isearch-printing-char`, `isearch-delete-char`, `isearch-repeat-forward`, `isearch-repeat-backward`, `isearch-forward`, `isearch-backward`
- **Value names:** `isearch-string`, `isearch-forward?`, `isearch-origin`, `isearch-current-match`, `isearch-success?`, `isearch-wrapped?`, `isearch-wrap-count`, `isearch-overlay-start`, `isearch-overlay-end`, `isearch-match-length`, `isearch-lazy-highlight-overlays`, `isearch-wrap-pause`, `isearch-wrap-stop`, `isearch-mode`, `isearch-mode-map`

### `lisp/keymap.mon`

Language-side keymap convenience surface.

- **Source size:** 36 lines
- **Function-like definitions indexed:** 3
- **Variable/value definitions indexed:** 0
- **Function names:** `key-strip-modifiers`, `key-valid-single?`, `key-valid?`

### `lisp/minibuffer.mon`

Minibuffer mode, completion/history defaults, and minibuffer keymap behavior.

- **Source size:** 77 lines
- **Function-like definitions indexed:** 3
- **Variable/value definitions indexed:** 4
- **Function names:** `completing-read`, `with-minibuffer-completions-window`, `read-theme`
- **Value names:** `completion-show-help`, `history-length`, `minibuffer-completion-auto-choose`, `minibuffer-mode-map`

### `lisp/minor-mode.mon`

Minor-mode registry, metadata, local/global toggling, mode hooks, and declaration helpers.

- **Source size:** 111 lines
- **Function-like definitions indexed:** 15
- **Variable/value definitions indexed:** 1
- **Function names:** `minor-mode-symbol`, `make-minor-mode-info`, `minor-mode-info-lighter`, `minor-mode-info-keymap`, `minor-mode-info-enable-hook`, `minor-mode-info-disable-hook`, `minor-mode-info-global?`, `register-minor-mode`, `get-minor-mode-info`, `parse-minor-mode-options`, `minor-mode-enable`, `minor-mode-disable`, `minor-mode-toggle`, `minor-mode-list`, `active-minor-modes`
- **Value names:** `minor-mode-table`

### `lisp/paren.mon`

Configurable show-paren logic, idle scheduling, native scanner integration, mismatch
behavior, and mode state.

- **Source size:** 237 lines
- **Function-like definitions indexed:** 13
- **Variable/value definitions indexed:** 23
- **Function names:** `show-paren--open?`, `show-paren--close?`, `show-paren--match-open`, `show-paren--match-close`, `show-paren--char-at`, `show-paren--scan-forward`, `show-paren--scan-backward`, `show-paren--find`, `show-paren--highlight`, `show-paren-function`, `show-paren--invalidate`, `show-paren--stop-timer`, `show-paren--start-timer`
- **Value names:** `show-paren-style`, `show-paren-delay`, `show-paren-priority`, `show-paren-context-when-offscreen`, `show-paren-not-in-comments-or-strings`, `show-paren-highlight-openparen`, `show-paren-ring-bell-on-mismatch`, `show-paren-when-point-inside-paren`, `show-paren-when-point-in-periphery`, `show-paren--native-function`, `show-paren--enabled`, `show-paren--idle-timer`, `show-paren--dirty`, `show-paren--last-buffer`, `show-paren--last-point`, `show-paren--hl-start`, `show-paren--hl-end`, `show-paren--hl1-start`, `show-paren--hl1-end`, `show-paren-mode-map`, `show-paren-mode--lisp-impl`, `show-paren-mode--lisp`, `show-paren-local-mode--lisp`

### `lisp/progmodes/c-mode.mon`

C major mode and multiline Tree-sitter highlight query.

- **Source size:** 183 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `c-mode-setup-treesitter`
- **Value names:** `c-treesit-highlight-query`, `c-mode-map`

### `lisp/progmodes/json-mode.mon`

JSON major mode and Tree-sitter highlight query.

- **Source size:** 56 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `json-mode-setup-treesitter`
- **Value names:** `json-treesit-highlight-query`, `json-mode-map`

### `lisp/progmodes/monad-mode.mon`

Monad major mode and Tree-sitter highlight query.

- **Source size:** 127 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `monad-mode-setup-treesitter`
- **Value names:** `monad-treesit-highlight-query`, `monad-mode-map`

### `lisp/progmodes/prog-mode.mon`

Base `prog-mode`/`special-mode` maps and programming-mode foundation.

- **Source size:** 26 lines
- **Function-like definitions indexed:** 0
- **Variable/value definitions indexed:** 2
- **Value names:** `prog-mode-map`, `special-mode-map`

### `lisp/progmodes/python-mode.mon`

Python major mode and Tree-sitter highlight query.

- **Source size:** 173 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `python-mode-setup-treesitter`
- **Value names:** `python-treesit-highlight-query`, `python-mode-map`

### `lisp/progmodes/rust-mode.mon`

Rust major mode and Tree-sitter highlight query.

- **Source size:** 183 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `rust-mode-setup-treesitter`
- **Value names:** `rust-treesit-highlight-query`, `rust-mode-map`

### `lisp/progmodes/scheme-mode.mon`

Scheme major mode and Tree-sitter highlight query.

- **Source size:** 115 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `scheme-mode-setup-treesitter`
- **Value names:** `scheme-treesit-highlight-query`, `scheme-mode-map`

### `lisp/progmodes/zig-mode.mon`

Zig major mode and Tree-sitter highlight query.

- **Source size:** 298 lines
- **Function-like definitions indexed:** 1
- **Variable/value definitions indexed:** 2
- **Function names:** `zig-mode-setup-treesitter`
- **Value names:** `zig-treesit-highlight-query`, `zig-mode-map`

### `lisp/rainbow-delimiters.mon`

Depth-based delimiter faces and enable/disable lifecycle.

- **Source size:** 213 lines
- **Function-like definitions indexed:** 10
- **Variable/value definitions indexed:** 6
- **Function names:** `rainbow-delimiters--enabled-flag`, `rainbow-delimiters--hook-installed-flag`, `rainbow-delimiters--face`, `rainbow-delimiters--remove-face`, `rainbow-delimiters--show-paren-face-flag`, `rainbow-delimiters--put`, `rainbow-delimiters--clear`, `rainbow-delimiters--ineligible-flag`, `rainbow-delimiters--fontify`, `rainbow-delimiters--refresh`
- **Value names:** `rainbow-delimiters-max-face-count`, `rainbow-delimiters--enabled`, `rainbow-delimiters--hook-installed`, `rainbow-delimiters--enabled-p`, `rainbow-delimiters--ineligible-p`, `rainbow-delimiters-mode`

### `lisp/rainbow-mode.mon`

Inline hexadecimal color faces cover every character, choose black or white by
WCAG relative luminance, and refresh on buffer edits, including Tree-sitter
major modes.

- **Source size:** 283 lines
- **Function-like definitions indexed:** 26
- **Variable/value definitions indexed:** 5
- **Function names:** `rainbow-mode--enabled-p`, `rainbow-mode--hex-digit-flag`, `rainbow-mode--word-char-flag`, `rainbow-mode--char-at`, `rainbow-mode--hex-end`, `rainbow-mode--named-color-end`, `rainbow-mode--named-color-value`, `rainbow-mode--hex-digit-value`, `rainbow-mode--hex-width`, `rainbow-mode--hex-byte-accumulate`, `rainbow-mode--hex-byte`, `rainbow-mode--linear-channel`, `rainbow-mode--relative-luminance`, `rainbow-mode--light-color-flag`, `rainbow-mode--initialize-faces`, `rainbow-mode--face-symbol`, `rainbow-mode--rainbow-face-flag`, `rainbow-mode--remove-face`, `rainbow-mode--show-paren-face-flag`, `rainbow-mode--put`, `rainbow-mode--put-range`, `rainbow-mode--clear`, `rainbow-mode--refresh`, `rainbow-mode--after-change`, `rainbow-turn-on`, `rainbow-turn-off`
- **Value names:** `rainbow-html-colors`, `rainbow-x-colors`, `rainbow-mode--enabled`, `rainbow-mode--faces-initialized`, `rainbow-mode`

### `lisp/savehist.mon`

Persistent history serialization/loading and periodic autosave through timers.

- **Source size:** 199 lines
- **Function-like definitions indexed:** 12
- **Variable/value definitions indexed:** 8
- **Function names:** `current-time`, `pretty-print`, `savehist-save`, `savehist-load`, `savehist-autosave`, `savehist-unload-function`, `savehist--mode-enable`, `savehist--mode-disable`, `savehist-mode`, `savehist-add-variable`, `savehist-remove-variable`, `savehist-save-immediately`
- **Value names:** `savehist-file`, `savehist-additional-variables`, `savehist-autosave-interval`, `savehist-save-minibuffer`, `savehist--enabled`, `savehist--last-autosave-time`, `savehist--timer`, `savehist-minibuffer-history-variables`

### `lisp/subr.mon`

Foundational Lisp-shaped helpers, booleans, prefix maps, symbol/list helpers, and `Syntax ->
Syntax` definitions including the Emacs-style `progn`, `defun`, `defvar`, and `setq`
transformers.

- **Source size:** 120 lines
- **Function-like definitions indexed:** 20
- **Variable/value definitions indexed:** 5
- **Function names:** `progn`, `defun`, `defvar`, `setq`, `caar`, `cadr`, `cddr`, `caddr`, `cdddr`, `cadddr`, `max-int`, `min-int`, `delq`, `variable-documentation`, `bob?`, `eob?`, `bol?`, `eol?`, `region-beginning`, `region-end`
- **Value names:** `f`, `t`, `ctl-x-map`, `ctl-x-4-map`, `ctl-x-5-map`

### `lisp/timer.mon`

Timer records, monotonic deadlines, one-shot/repeating/idle timer behavior, pre-callback
repeat scheduling, callback-safe cancellation, and host-backed deadline identity.

- **Source size:** 184 lines
- **Function-like definitions indexed:** 21
- **Variable/value definitions indexed:** 4
- **Function names:** `timer-current-time`, `timer-note-activity`, `make-timer`, `timer-id`, `timer-function`, `timer-interval`, `timer-next-run`, `timer-repeat?`, `timer-set-next-run!`, `run-at-time`, `run-with-timer`, `run-with-idle-timer`, `timer-idle?`, `timer-remove`, `cancel-timer`, `cancel-function-timers`, `timer-active?`, `timer-event-handler`, `list-timers`, `run-with-timer-check`, `run-at-time-with-delay`
- **Value names:** `timer-list`, `timer-deadlines`, `timer-next-id`, `timer-last-activity`

### `lisp/treesit-explorer.mon`

A read-only syntax-tree explorer derived mode with source-buffer tracking and navigation.

- **Source size:** 186 lines
- **Function-like definitions indexed:** 13
- **Variable/value definitions indexed:** 5
- **Function names:** `treesit-explorer--face-id`, `treesit-explorer--node-range`, `treesit-explorer--face-line`, `treesit-explorer--highlight`, `treesit-explorer--render`, `treesit-explorer-refresh`, `treesit-explorer--visit`, `treesit-explorer-visit-node`, `treesit-explorer-edit-node`, `treesit-explorer-next-node`, `treesit-explorer-previous-node`, `treesit-explorer-quit`, `treesit-debug-tree`
- **Value names:** `treesit-explorer--heading-face`, `treesit-explorer--node-face`, `treesit-explorer--source-buffer`, `treesit-explorer--source-name`, `treesit-explorer-mode-map`

### `lisp/nerd-icons.mon`

The icons of nerd-icons.el and nerd-icons-dired.el: the tables that choose an icon and
its face by file name, extension, directory or major mode, and `nerd-icons-dired-mode`,
which shows one before each name in Dired. The icon is a `display` property on the space
before the name, so the text of the listing stays that of `ls`. `nerd-icons-set-extension`,
`-file`, `-directory` and `-mode` change the choices; `nerd-icons-insert` inserts any glyph
of `etc/nerd-icons.txt` by name. `nerd-icons-project-face-function` colors repositories.

### `lisp/marginalia.mon`

Annotations of file candidates: permissions with a face for each character, the owner if it
is someone else, the size, and the age or date (`marginalia-max-relative-age`).

### `lisp/which-key.mon`

The options, faces and commands of which-key, as in the package of that name in Emacs;
`src/which_key.c` collects, lays out and shows the bindings. After `which-key-idle-delay`
seconds an unfinished key sequence gets a window along the bottom of the frame, at most
`which-key-side-window-max-height` high, with the keys in sorted columns and the sequence in
the echo area. `C-h` pages through it (`n`, `p`), undoes a key (`u`), toggles docstrings (`d`),
shows help (`h`) or aborts (`a`). `which-key-show-doc` independently displays the invoked
command's docstring with `font-lock-doc-face`, including when the popup mode is disabled, and
`which-key-show-doc-key` puts the invoking key before it; both default to nil.

Not implemented: the `minibuffer`, `frame` and custom popup types, two alternative side
window locations, `which-key-show-remaining-keys`, paging prefixes, and evil and god-mode
support.

- **Source size:** 226 lines
- **Function-like definitions indexed:** 3
- **Variable/value definitions indexed:** 42
- **Function names:** `which-key--update`, `which-key-add-key-based-replacements`, `which-key--show-command-documentation`
- **Value names:** `which-key-idle-delay`, `which-key-idle-secondary-delay`, `which-key-echo-keystrokes`, `which-key-max-description-length`, `which-key-min-column-description-width`, `which-key-add-column-padding`, `which-key-unicode-correction`, `which-key-separator`, `which-key-ellipsis`, `which-key-prefix-prefix`, `which-key-replacement-alist`, `which-key-allow-multiple-replacements`, `which-key-show-docstrings`, `which-key-highlighted-command-list`, `which-key-special-keys`, `which-key-buffer-name`, `which-key-init-buffer-hook`, `which-key-show-prefix`, `which-key-min-display-lines`, `which-key-max-display-columns`, `which-key-side-window-location`, `which-key-side-window-max-width`, `which-key-side-window-max-height`, `which-key-sort-order`, `which-key-sort-uppercase-first`, `which-key-use-C-h-commands`, `which-key-show-early-on-C-h`, `which-key-allow-regexps`, `which-key-inhibit-regexps`, `which-key-inhibit`, `which-key-lighter`, `which-key-show-doc`, `which-key-show-doc-key`, `which-key--prefix-title-alist`, `which-key--keymap-names`, `which-key-mode--enabled`, `which-key--timer`, `which-key--secondary-timer-active`, `which-key--echo-keystrokes-backup`, `which-key--stop-timer`, `which-key--start-timer`, `which-key-mode`

## Appendix B. Theme inventory

All theme sources in this checkout use `.mon`. Theme-source and all-theme tests exist so
runtime migration work cannot leave half the visual library stranded on a retired language
path.

- **`city-lights`** — `etc/themes/city-lights-theme.mon` — 77 source lines.
- **`dark+`** — `etc/themes/dark+-theme.mon` — 72 source lines.
- **`dark-one`** — `etc/themes/dark-one-theme.mon` — 76 source lines.
- **`flatwhite`** — `etc/themes/flatwhite-theme.mon` — 78 source lines.
- **`kaolin-bubblegum`** — `etc/themes/kaolin-bubblegum-theme.mon` — 77 source lines.
- **`kaolin-dark`** — `etc/themes/kaolin-dark-theme.mon` — 77 source lines.
- **`kaolin-eclipse`** — `etc/themes/kaolin-eclipse-theme.mon` — 71 source lines.
- **`kaolin-galaxy`** — `etc/themes/kaolin-galaxy.mon` — 69 source lines.
- **`kaolin-ocean`** — `etc/themes/kaolin-ocean-theme.mon` — 77 source lines.
- **`kaolin-temple`** — `etc/themes/kaolin-temple-theme.mon` — 76 source lines.
- **`modus-operandi-deuteranopia`** — `etc/themes/modus-operandi-deuteranopia-theme.mon` — 79 source lines.
- **`modus-operandi`** — `etc/themes/modus-operandi-theme.mon` — 79 source lines.
- **`modus-operandi-tinted`** — `etc/themes/modus-operandi-tinted-theme.mon` — 79 source lines.
- **`modus-operandi-tritanopia`** — `etc/themes/modus-operandi-tritanopia-theme.mon` — 79 source lines.
- **`modus-vivendi-deuteranopia`** — `etc/themes/modus-vivendi-deuteranopia-theme.mon` — 79 source lines.
- **`modus-vivendi`** — `etc/themes/modus-vivendi-theme.mon` — 79 source lines.
- **`modus-vivendi-tinted`** — `etc/themes/modus-vivendi-tinted-theme.mon` — 79 source lines.
- **`modus-vivendi-tritanopia`** — `etc/themes/modus-vivendi-tritanopia-theme.mon` — 79 source lines.
- **`molokai`** — `etc/themes/molokai-theme.mon` — 77 source lines.
- **`monokai-ristretto`** — `etc/themes/monokai-ristretto-theme.mon` — 77 source lines.
- **`nord`** — `etc/themes/nord-theme.mon` — 77 source lines.
- **`the-matrix`** — `etc/themes/the-matrix-theme.mon` — 77 source lines.
- **`tomorrow-night`** — `etc/themes/tomorrow-night-theme.mon` — 78 source lines.

## Appendix C. Tree-sitter inventory

- `etc/tree-sitter/c.so`
- `etc/tree-sitter/json.so`
- `etc/tree-sitter/monad.so`
- `etc/tree-sitter/python.so`
- `etc/tree-sitter/rust.so`
- `etc/tree-sitter/scheme.so`
- `etc/tree-sitter/zig.so`

Parser binaries are deployment artifacts rather than language semantics. The corresponding
major-mode modules and C Tree-sitter integration define how parser output becomes editor
state and face spans.

## Appendix D. Native command inventory

This is a source-derived index of commands registered through the native command macro in
the current C tree. The complete dynamic API is larger because many non-command primitives
are published through other registration paths.

1. `backward-char`
2. `backward-kill-word`
3. `backward-list`
4. `backward-page`
5. `backward-paragraph`
6. `backward-sexp`
7. `backward-word`
8. `beginning-of-buffer`
9. `beginning-of-defun`
10. `beginning-of-line`
11. `beginning-of-visual-line`
12. `capitalize-word`
13. `copy-region-as-kill`
14. `count-lines-page`
15. `delete-backward-char`
16. `delete-char`
17. `delete-indentation`
18. `describe-face`
19. `describe-variable`
20. `disable-theme`
21. `down-list`
22. `downcase-word`
23. `duplicate-dwim`
24. `duplicate-line`
25. `duplicate-region`
26. `end-of-buffer`
27. `end-of-defun`
28. `end-of-line`
29. `end-of-visual-line`
30. `eval-last-sexp`
31. `eval-print-last-sexp`
32. `exchange-point-and-mark`
33. `exit-recursive-edit`
34. `fit-window-to-buffer`
35. `forward-char`
36. `forward-list`
37. `forward-page`
38. `forward-paragraph`
39. `forward-sexp`
40. `forward-word`
41. `goto-char`
42. `kill-buffer`
43. `kill-line`
44. `kill-sexp`
45. `kill-word`
46. `line-move`
47. `line-move-logical`
48. `line-move-visual`
49. `load-theme`
50. `mark-page`
51. `mark-sexp`
52. `newline`
53. `next-buffer`
54. `next-line`
55. `next-logical-line`
56. `open-line`
57. `previous-buffer`
58. `previous-line`
59. `previous-logical-line`
60. `quoted-insert`
61. `read-only-mode`
62. `save-buffer`
63. `set-goal-column`
64. `set-mark-command`
65. `split-line`
66. `switch-to-buffer`
67. `transpose-chars`
68. `transpose-lines`
69. `transpose-words`
70. `upcase-word`
71. `yank`

This checkout exposes 71 command names through the `REGISTER_COMMAND` macro alone.
Additional interactive procedures can be defined in Monad, registered through other native
helpers, or created by the shipped modules.

## Appendix E. Test inventory

The inventory below intentionally includes focused tests, fixtures, and differential cases.
A large test tree is part of the project’s architecture: it is the executable record of
which invariants are important enough not to trust to memory.

- `tests/NOTES.org` — Test support file. (3 lines)
- `tests/alist-boundary.sh` — Shell integration/regression driver. (24 lines)
- `tests/all-lisp-modules-monad.sh` — Monad runtime/image/module integration. (62 lines)
- `tests/all-themes-monad.mon` — Theme loading/source behavior. (39 lines)
- `tests/bench/emacs.el` — Test support file. (51 lines)
- `tests/bench/functions.py` — Test support file. (526 lines)
- `tests/bench/presentation.py` — Test support file. (109 lines)
- `tests/bench/run.py` — Test support file. (194 lines)
- `tests/bench/runtime.c` — Native C unit/integration test. (100 lines)
- `tests/bench/test_runner.py` — Test support file. (156 lines)
- `tests/build-purity.sh` — Architecture/runtime purity guard. (12 lines)
- `tests/c-mode-incremental-highlighting.mon` — Tree-sitter/highlighting behavior. (10 lines)
- `tests/c-mode-treesit.mon` — Tree-sitter/highlighting behavior. (6 lines)
- `tests/cases/api-arity.el` — GNU Emacs differential case. (20 lines)
- `tests/cases/api-arity.mon` — GNU Emacs differential case. (16 lines)
- `tests/cases/api-present.el` — GNU Emacs differential case. (35 lines)
- `tests/cases/api-present.mon` — GNU Emacs differential case. (34 lines)
- `tests/cases/completion.el` — Completion behavior or completion-core unit test. (25 lines)
- `tests/cases/completion.mon` — Completion behavior or completion-core unit test. (28 lines)
- `tests/cases/frames.el` — Frame/window behavior. (15 lines)
- `tests/cases/frames.mon` — Frame/window behavior. (14 lines)
- `tests/cases/indexing.el` — GNU Emacs differential case. (17 lines)
- `tests/cases/indexing.mon` — GNU Emacs differential case. (14 lines)
- `tests/cases/markers.el` — GNU Emacs differential case. (31 lines)
- `tests/cases/markers.mon` — GNU Emacs differential case. (30 lines)
- `tests/cases/point.el` — GNU Emacs differential case. (110 lines)
- `tests/cases/point.mon` — GNU Emacs differential case. (106 lines)
- `tests/cases/prefix-arg.el` — GNU Emacs differential case. (55 lines)
- `tests/cases/prefix-arg.mon` — GNU Emacs differential case. (46 lines)
- `tests/cases/smoke.el` — GNU Emacs differential case. (49 lines)
- `tests/cases/smoke.mon` — GNU Emacs differential case. (40 lines)
- `tests/cases/undo-properties.el` — GNU Emacs differential case. (34 lines)
- `tests/cases/undo-properties.mon` — GNU Emacs differential case. (33 lines)
- `tests/cases/undo-utf8.el` — GNU Emacs differential case. (18 lines)
- `tests/cases/undo-utf8.mon` — GNU Emacs differential case. (17 lines)
- `tests/cases/words.el` — GNU Emacs differential case. (100 lines)
- `tests/cases/words.mon` — GNU Emacs differential case. (108 lines)
- `tests/closure-rest-parity.mon` — Monad source integration/regression program. (22 lines)
- `tests/closure-rest-parity.org` — Test support file. (39 lines)
- `tests/completion-core.c` — Completion behavior or completion-core unit test. (97 lines)
- `tests/contracts.sh` — Shell integration/regression driver. (118 lines)
- `tests/debugger-report.c` — Diagnostic report spans, including source-link classification for host-boundary paths.
- `tests/default-variable-parity.mon` — Monad source integration/regression program. (80 lines)
- `tests/default-variable-parity.org` — Test support file. (46 lines)
- `tests/command-apropos.mon` — Command-only Apropos behavior and navigation. (37 lines)
- `tests/describe-face.input` — Help/debugger/reporting behavior. (1 lines)
- `tests/describe-face.mon` — Help/debugger/reporting behavior. (17 lines)
- `tests/describe-function-cache-invalidate.mon` — Help/debugger/reporting behavior. (11 lines)
- `tests/describe-function-cache-warm.mon` — Help/debugger/reporting behavior. (4 lines)
- `tests/describe-function-cache.input` — Help/debugger/reporting behavior. (3 lines)
- `tests/describe-function.input` — Help/debugger/reporting behavior. (1 lines)
- `tests/describe-function.mon` — Help/debugger/reporting behavior. (16 lines)
- `tests/describe-key.mon` — Help/debugger/reporting behavior. (8 lines)
- `tests/describe-keymap.mon` — Help/debugger/reporting behavior. (28 lines)
- `tests/help-report-mode.mon` — Help report mode and navigation behavior. (28 lines)
- `tests/describe-variable-cache.input` — Help/debugger/reporting behavior. (2 lines)
- `tests/describe-variable-cache.mon` — Help/debugger/reporting behavior. (10 lines)
- `tests/describe-variable-doc.input` — Help/debugger/reporting behavior. (1 lines)
- `tests/describe-variable-doc.mon` — Help/debugger/reporting behavior. (25 lines)
- `tests/describe-variable-value.input` — Help/debugger/reporting behavior. (1 lines)
- `tests/describe-variable-value.mon` — Help/debugger/reporting behavior. (16 lines)
- `tests/diredfl.mon` — Diredfl face and mode behavior, including activation from a Dired jump. (224 lines)
- `tests/diredfl.sh` — Diredfl live-listing integration. (22 lines)
- `tests/down-list.mon` — Monad source integration/regression program. (14 lines)
- `tests/eval-monad.sh` — Monad runtime/image/module integration. (59 lines)
- `tests/face-shader-api.sh` — Shader-name, theme, inheritance, and override regression. (52 lines)
- `tests/face-shader-init.mon` — Monad source integration/regression program. (14 lines)
- `tests/file-completion.mon` — Completion behavior or completion-core unit test. (41 lines)
- `tests/files-isearch-dired.sh` — File/Dired behavior, including q restoration to the visited buffer. (136 lines)
- `tests/fixtures/diagnostic-missing.mon` — Test fixture consumed by another regression. (1 lines)
- `tests/fixtures/module-library-behaviors.mon` — Test fixture consumed by another regression. (140 lines)
- `tests/fixtures/module-load-failure.mon` — Test fixture consumed by another regression. (2 lines)
- `tests/fixtures/monad-image.mon` — Monad runtime/image/module integration. (3 lines)
- `tests/frame-config-hotpath.sh` — Performance-path regression probe. (36 lines)
- `tests/frame-keybindings-monad.mon` — Frame/window behavior. (24 lines)
- `tests/generic-predicate-parity.mon` — Monad source integration/regression program. (23 lines)
- `tests/generic-predicate-parity.org` — Test support file. (33 lines)
- `tests/global-keymap-smoke.mon` — Keymap/interactive dispatch behavior. (43 lines)
- `tests/global-keymap-smoke.sh` — Keymap/interactive dispatch behavior. (17 lines)
- `tests/gui-frame-pacing.sh` — Performance-path regression probe. (12 lines)
- `tests/gui-frames.sh` — Frame/window behavior. (77 lines)
- `tests/interactive-command-surface.mon` — Keymap/interactive dispatch behavior. (24 lines)
- `tests/interactive-dispatch-regressions.sh` — Keymap/interactive dispatch behavior. (26 lines)
- `tests/interactive-error.mon` — Keymap/interactive dispatch behavior. (87 lines)
- `tests/isearch-key-dispatch.mon` — Keymap/interactive dispatch behavior. (15 lines)
- `tests/key-validation.sh` — Keymap/interactive dispatch behavior. (12 lines)
- `tests/keychord-binding-snapshot.mon` — Keymap/interactive dispatch behavior. (13 lines)
- `tests/keychord-dispatch.mon` — Keymap/interactive dispatch behavior. (10 lines)
- `tests/keychord-embedding-hotpath.sh` — Performance-path regression probe. (57 lines)
- `tests/keychord-hotpath.sh` — Performance-path regression probe. (120 lines)
- `tests/keychord-monad.mon` — Keymap/interactive dispatch behavior. (7 lines)
- `tests/keychord-repeat-hotpath.sh` — Performance-path regression probe. (43 lines)
- `tests/keymap-lifecycle.sh` — Keymap/interactive dispatch behavior. (13 lines)
- `tests/logical-short-circuit.mon` — Monad source integration/regression program. (27 lines)
- `tests/logical-value-return-gap.mon` — Monad source integration/regression program. (8 lines)
- `tests/logical-value-return-gap.sh` — Shell integration/regression driver. (13 lines)
- `tests/macro-probe.mon` — Monad source integration/regression program. (35 lines)
- `tests/mark-scratch-rainbow.sh` — Shell integration/regression driver. (102 lines)
- `tests/marginalia-annotation.mon` — Library/theme Marginalia rows, aligned UTF-8 truncation, and face-preserving rendering. (95 lines)
- `tests/vertico-render.mon` — Candidate rendering, selected-face preservation, and pagination. (36 lines)
- `tests/mem/cases/_base.mon` — GNU Emacs differential case. (6 lines)
- `tests/mem/cases/buffers.mon` — GNU Emacs differential case. (11 lines)
- `tests/mem/cases/faces.mon` — GNU Emacs differential case. (11 lines)
- `tests/mem/cases/frames.mon` — Frame/window behavior. (5 lines)
- `tests/mem/cases/insert.mon` — GNU Emacs differential case. (14 lines)
- `tests/mem/cases/keys.mon` — Keymap/interactive dispatch behavior. (9 lines)
- `tests/mem/cases/killring.mon` — GNU Emacs differential case. (15 lines)
- `tests/mem/cases/motion.mon` — GNU Emacs differential case. (20 lines)
- `tests/mem/cases/sexp.mon` — GNU Emacs differential case. (15 lines)
- `tests/mem/cases/textprop.mon` — GNU Emacs differential case. (14 lines)
- `tests/mem/cases/undo.mon` — GNU Emacs differential case. (14 lines)
- `tests/mem/cases/windows.mon` — Frame/window behavior. (11 lines)
- `tests/memcheck.sh` — Shell integration/regression driver. (101 lines)
- `tests/message-properties.mon` — Monad source integration/regression program. (6 lines)
- `tests/messages-motion.mon` — Monad source integration/regression program. (119 lines)
- `tests/migrated-keymap-parity.mon` — Keymap/interactive dispatch behavior. (20 lines)
- `tests/minibuffer-dispatch.mon` — Monad source integration/regression program. (13 lines)
- `tests/minibuffer-map-monad.sh` — Monad runtime/image/module integration. (24 lines)
- `tests/modeline-hotpath.sh` — Performance-path regression probe. (21 lines)
- `tests/module-load-diagnostics.mon` — Monad source integration/regression program. (9 lines)
- `tests/module-load-diagnostics.sh` — Shell integration/regression driver. (18 lines)
- `tests/mon-source-purity.sh` — Architecture/runtime purity guard. (23 lines)
- `tests/monad-diagnostics.sh` — Monad runtime/image/module integration. (55 lines)
- `tests/monad-editor-stubs.c` — Monad runtime/image/module integration. (37 lines)
- `tests/monad-editor.c` — Monad runtime/image/module integration. (45 lines)
- `tests/monad-host.c` — Monad runtime/image/module integration. (61 lines)
- `tests/monad-image.c` — Monad runtime/image/module integration. (138 lines)
- `tests/monad-runtime-surface.mon` — Monad runtime/image/module integration. (66 lines)
- `tests/monad-sdk-relink.sh` — Monad runtime/image/module integration. (12 lines)
- `tests/mouse-wheel-fixture.mon` — Monad source integration/regression program. (50 lines)
- `tests/mouse-wheel-scroll.c` — Native C unit/integration test. (31 lines)
- `tests/mouse-wheel-scroll.sh` — Shell integration/regression driver. (86 lines)
- `tests/mx-completion.mon` — M-x command metadata and completion, including theme/library commands. (39 lines)
- `tests/mx-monad.sh` — Keymap/interactive dispatch behavior. (14 lines)
- `tests/no-guile-build-config.sh` — Architecture/runtime purity guard. (12 lines)
- `tests/no-guile-runtime.sh` — Architecture/runtime purity guard. (28 lines)
- `tests/output-ports.sh` — Shell integration/regression driver. (18 lines)
- `tests/prelude.el` — Test support file. (88 lines)
- `tests/prelude.mon` — Monad source integration/regression program. (83 lines)
- `tests/rainbow-mode.mon` — Monad source integration/regression program. (146 lines)
- `tests/report-only.txt` — Test support file. (15 lines)
- `tests/run.sh` — Shell integration/regression driver. (128 lines)
- `tests/runtime-purity.sh` — Architecture/runtime purity guard. (28 lines)
- `tests/savehist-nullable.mon` — History persistence behavior. (20 lines)
- `tests/savehist-persistence.org` — History persistence behavior. (68 lines)
- `tests/savehist-persistence.sh` — History persistence behavior. (143 lines)
- `tests/scratch-scheme-mode.mon` — Scratch mode, relative directory visits, respawn, and programming-hook behavior. (62 lines)
- `tests/show-paren-bridge-safety.mon` — Monad source integration/regression program. (12 lines)
- `tests/show-paren-delay.mon` — Monad source integration/regression program. (8 lines)
- `tests/show-paren-dired-timer.mon` — Timer identity/deadline behavior. (23 lines)
- `tests/show-paren-dired-timer.sh` — Timer identity/deadline behavior. (9 lines)
- `tests/show-paren.sh` — Shell integration/regression driver. (138 lines)
- `tests/text-properties-kill.mon` — Monad source integration/regression program. (15 lines)
- `tests/face-remap.mon` — Relative/base symbol and plist remaps, precedence, cookie removal, buffer-face mode switching, and transient/global text-scale dispatch. (208 lines)
- `tests/hl-todo-treesit.mon` — Tree-sitter comment-only TODO highlighting, insertion, navigation, occurrence results, and global-mode activation. (137 lines)
- `tests/modeline-format-visible.mon` — Buffer-local mode-line visibility behavior. (13 lines)
- `tests/text-scale-dispatch.mon` — Interactive text-scale repeat dispatch, minibuffer isolation, cancellation on movement and C-g, C-x x t fallthrough, and C-x C-0 reset. (143 lines)
- `tests/text-scale-scope.sh` — Shell integration/regression driver. (35 lines)
- `tests/text-scale.sh` — Shell integration/regression driver. (28 lines)
- `tests/theme-monad.mon` — Theme loading/source behavior. (7 lines)
- `tests/theme-source-inventory.sh` — Theme loading/source behavior. (18 lines)
- `tests/timer-identity.mon` — Timer identity/deadline behavior. (24 lines)
- `tests/timer-repeat-deadline.mon` — Timer identity/deadline behavior. (29 lines)
- `tests/transpose-lines.mon` — Monad source integration/regression program. (21 lines)
- `tests/treesit-explorer.sh` — Tree-sitter/highlighting behavior. (27 lines)
- `tests/treesit-query-literals.sh` — Tree-sitter/highlighting behavior. (13 lines)
- `tests/vulkan-validation-policy.sh` — Shell integration/regression driver. (13 lines)
- `tests/which-key.mon` — Popup layout, faces, window and command dispatch, and styled echo-area key behavior.
- `tests/which-key-ui.sh` — The popup with real keys.
- `tests/window-command-monad.mon` — Frame/window behavior. (11 lines)

## Appendix F. Header/API index

The following index is mechanically extracted from public-ish top-level headers. It is
useful for orientation, but only declarations explicitly documented as stable should be
treated as compatibility promises. Internal headers and implementation-bearing headers are
included because this is currently a single-repository editor, not a frozen SDK.

### `buffer.h`

- **`make_sparse_keymap`** — `KeyChordMap* make_sparse_keymap(void);`
- **`use_local_map`** — `void use_local_map(KeyChordMap *local_map, Buffer *buf);`
- **`current_local_map`** — `KeyChordMap* current_local_map(Buffer *buf);`
- **`current_global_map`** — `KeyChordMap* current_global_map(void);`
- **`buffer_create`** — `Buffer* buffer_create(const char *name);`
- **`buffer_destroy`** — `void buffer_destroy(Buffer *buffer);`
- **`buffer_shader_event_clear`** — `void buffer_shader_event_clear(FaceShaderEditEvent **event);`
- **`buffer_reset_hotpath_profile`** — `void buffer_reset_hotpath_profile(void);`
- **`buffer_shader_insert_event_reuses`** — `uint64_t buffer_shader_insert_event_reuses(void);`
- **`buffer_note_shader_insert_event_reuse`** — `void buffer_note_shader_insert_event_reuse(void);`
- **`destroy_all_buffers`** — `void destroy_all_buffers(void);`
- **`get_buffer`** — `Buffer *get_buffer(const char *name);`
- **`get_buffer_create`** — `Buffer *get_buffer_create(const char *name);`
- **`set_buffer`** — `void set_buffer(Buffer *buf);`
- **`switch_to_buffer`** — `void switch_to_buffer(Buffer *buf);`
- **`other_buffer`** — `Buffer *other_buffer();`
- **`do_kill_buffer`** — `void do_kill_buffer(Buffer *buf);`
- **`kill_buffer`** — `void kill_buffer();`
- **`kill_current_buffer`** — `void kill_current_buffer();`
- **`next_buffer`** — `void next_buffer();`
- **`previous_buffer`** — `void previous_buffer();`
- **`set_point`** — `void set_point(size_t new_pt);`
- **`goto_char`** — `size_t goto_char(size_t pos);`
- **`move_point`** — `void move_point(int delta);`
- **`newline_cache_invalidate`** — `void newline_cache_invalidate(Buffer *buf);`
- **`newline_cache_apply_edit`** — `void newline_cache_apply_edit(Buffer *buf, size_t pos, size_t delete_chars, const char *insert_text, size_t insert_bytes, size_t insert_chars);`
- **`newline_cache_fast_updates`** — `uint64_t newline_cache_fast_updates(void);`
- **`count_lines`** — `ptrdiff_t count_lines(Buffer *buf, size_t start, size_t end);`
- **`line_number_at_pos`** — `ptrdiff_t line_number_at_pos(Buffer *buf, size_t pos);`
- **`line_at_char`** — `size_t line_at_char(Buffer *buf, size_t pos);`
- **`next_line_at_char`** — `size_t next_line_at_char(Buffer *buf, size_t pos);`
- **`buffer_line_count`** — `size_t buffer_line_count(Buffer *buf);`
- **`line_index_at_pos`** — `size_t line_index_at_pos(Buffer *buf, size_t pos);`
- **`line_start_for_line`** — `size_t line_start_for_line(Buffer *buf, size_t line);`
- **`wrap_cache_invalidate`** — `void wrap_cache_invalidate(Buffer *buf);`
- **`wrap_cache_ensure`** — `void wrap_cache_ensure(Buffer *buf, float window_width, float max_x);`
- **`wrap_cache_visual_line_at`** — `size_t wrap_cache_visual_line_at(Buffer *buf, size_t char_pos);`
- **`init_buffer_locals`** — `void init_buffer_locals(void);`
- **`is_automatically_buffer_local`** — `bool is_automatically_buffer_local(Lisp symbol);`
- **`mark_automatically_buffer_local`** — `void mark_automatically_buffer_local(Lisp symbol);`
- **`set_default`** — `void set_default(Lisp symbol, Lisp value);`
- **`default_value`** — `Lisp default_value(Lisp symbol);`
- **`default_variable_p`** — `bool default_variable_p(Lisp symbol);`
- **`buffer_default_variables`** — `Lisp buffer_default_variables(void);`
- **`buffer_local_value`** — `Lisp buffer_local_value(Lisp variable, Buffer *buf);`
- **`buffer_set`** — `Lisp buffer_set(Lisp symbol, Lisp newval, Buffer *buf);`
- **`local_variable_p`** — `bool local_variable_p(Lisp symbol, Buffer *buf);`
- **`local_variable_if_set_p`** — `bool local_variable_if_set_p(Lisp symbol, Buffer *buf);`
- **`kill_local_variable`** — `Lisp kill_local_variable(Lisp symbol, Buffer *buf);`
- **`kill_all_local_variables`** — `void kill_all_local_variables(Buffer *buf);`
- **`buffer_local_variables`** — `Lisp buffer_local_variables(Buffer *buf);`
- **`enable_minor_mode`** — `void enable_minor_mode(Lisp mode_symbol, Buffer *buf);`
- **`disable_minor_mode`** — `void disable_minor_mode(Lisp mode_symbol, Buffer *buf);`
- **`minor_mode_active_p`** — `bool minor_mode_active_p(Lisp mode_symbol, Buffer *buf);`
- **`prefix_arg`** — `PrefixArg prefix_arg(void);`
- **`prefix_arg_set`** — `void prefix_arg_set(PrefixArg argument);`
- **`get_prefix_arg`** — `int get_prefix_arg(void);`
- **`set_prefix_arg`** — `void set_prefix_arg(int value);`
- **`clear_prefix_arg`** — `void clear_prefix_arg(void);`
- **`prefix_arg_is_set`** — `bool prefix_arg_is_set(void);`
- **`prefix_arg_is_number`** — `bool prefix_arg_is_number(void);`
- **`prefix_arg_to_lisp`** — `Lisp prefix_arg_to_lisp(PrefixArg argument);`
- **`prefix_arg_from_lisp`** — `bool prefix_arg_from_lisp(Lisp value, PrefixArg *argument);`
- **`prefix_arg_begin_command`** — `void prefix_arg_begin_command(const char *command);`
- **`prefix_arg_end_command`** — `void prefix_arg_end_command(void);`
- **`prefix_arg_variable_changed`** — `void prefix_arg_variable_changed(Lisp symbol, Lisp value);`
- **`bind_command_in_map`** — `bool bind_command_in_map(KeyChordMap *map, const char *notation, const char *command);`
- **`universal_argument`** — `void universal_argument(void);`
- **`negative_argument`** — `void negative_argument(void);`
- **`digit_argument`** — `void digit_argument(const char *notation);`
- **`is_kill_command`** — `bool is_kill_command(Lisp proc);`
- **`is_kill_command_name`** — `bool is_kill_command_name(const char *name);`
- **`kill_word`** — `void kill_word();`
- **`backward_kill_word`** — `void backward_kill_word();`
- **`is_pair`** — `bool is_pair(uint32_t left, uint32_t right);`
- **`lisp_goto_char`** — `Lisp lisp_goto_char(Lisp pos);`
- **`init_draw_cache`** — `void init_draw_cache(void);`
- **`refresh_draw_config`** — `void refresh_draw_config(void);`
- **`profile_draw_config_hotpath`** — `void profile_draw_config_hotpath(void);`
- **`find_start_position`** — `size_t find_start_position(Buffer *buffer, Window *win, float *out_start_y);`
- **`measure_line_max_font_height`** — `float measure_line_max_font_height(Buffer *buffer, size_t line_start, size_t line_end, float default_lh);`
- **`draw_buffer`** — `void draw_buffer(Buffer *buffer, Window *win, float start_x, float start_y);`
- **`draw_cursor`** — `void draw_cursor(Buffer *buffer, Window *win, float start_x, float start_y);`
- **`reset_cursor_blink`** — `void reset_cursor_blink(Buffer *buffer);`
- **`adjust_all_window_points_after_modification`** — `void adjust_all_window_points_after_modification(size_t pos, int delta);`
- **`append_to_buffer`** — `void append_to_buffer(Buffer *target, size_t start, size_t end);`

### `buffer_edit.h`

- **`buffer_fragment_init`** — `void buffer_fragment_init(BufferFragment *fragment);`
- **`buffer_fragment_capture`** — `bool buffer_fragment_capture(Buffer *buffer, size_t start, size_t count, BufferFragment *fragment);`
- **`buffer_fragment_free`** — `void buffer_fragment_free(BufferFragment *fragment);`
- **`buffer_fragment_append`** — `bool buffer_fragment_append(BufferFragment *dst, const BufferFragment *tail);`
- **`buffer_edit_transaction_begin`** — `void buffer_edit_transaction_begin(Buffer *buffer);`
- **`buffer_edit_transaction_end`** — `void buffer_edit_transaction_end(Buffer *buffer);`
- **`buffer_edit_replace`** — `bool buffer_edit_replace(Buffer *buffer, size_t pos, size_t delete_chars, const char *insert_text, size_t insert_bytes, unsigned flags, const TextPropSnapshot *restore_properties, size_t *inserted_chars_out);`
- **`buffer_edit_insert`** — `bool buffer_edit_insert(Buffer *buffer, size_t pos, const char *text, size_t bytes, unsigned flags, size_t *inserted_chars_out);`
- **`buffer_edit_delete`** — `bool buffer_edit_delete(Buffer *buffer, size_t pos, size_t count, unsigned flags);`
- **`buffer_edit_replace_fragment`** — `bool buffer_edit_replace_fragment(Buffer *buffer, size_t pos, size_t delete_chars, const BufferFragment *fragment, unsigned flags);`
- **`buffer_edit_insert_fragment`** — `bool buffer_edit_insert_fragment(Buffer *buffer, size_t pos, const BufferFragment *fragment, unsigned flags);`

### `completion.h`

- **`glemax_completion`** — `monad_status_t glemax_completion( monad_object_space_t *space, GlemaxCompletionAction action, monad_value_t *string, monad_value_t *collection, monad_value_t *predicate, bool ignore_case, monad_value_t **result, monad_error_t *error);`

### `debugger_report.h`

- **`lisp_render_debugger_report`** — `char *lisp_render_debugger_report(const LispDebuggerDiagnostic *diagnostic);`

### `edit.h`

- **`insert`** — `void insert(const char *text);`
- **`quoted_insert`** — `void quoted_insert();`
- **`quoted_insert_interceptor`** — `bool quoted_insert_interceptor(int key, int action, int mods);`
- **`self_insert_command`** — `void self_insert_command();`
- **`delete_backward_char`** — `void delete_backward_char();`
- **`delete_char`** — `void delete_char();`
- **`newline`** — `void newline();`
- **`open_line`** — `void open_line();`
- **`split_line`** — `void split_line();`
- **`line_beginning_position`** — `size_t line_beginning_position(int n);`
- **`line_end_position`** — `size_t line_end_position(int n);`
- **`current_column`** — `size_t current_column();`
- **`set_goal_column`** — `void set_goal_column();`
- **`update_goal_column`** — `void update_goal_column();`
- **`clear_line_move_visual_goal_x`** — `void clear_line_move_visual_goal_x(void);`
- **`edit_reset_hotpath_profile`** — `void edit_reset_hotpath_profile(void);`
- **`edit_goal_cache_fast_updates`** — `uint64_t edit_goal_cache_fast_updates(void);`
- **`read_only_mode`** — `void read_only_mode();`
- **`save_buffer`** — `void save_buffer();`
- **`forward_char`** — `void forward_char();`
- **`backward_char`** — `void backward_char();`
- **`line_move`** — `void line_move();`
- **`line_move_logical`** — `void line_move_logical();`
- **`line_move_visual`** — `void line_move_visual();`
- **`next_line`** — `void next_line();`
- **`previous_line`** — `void previous_line();`
- **`next_logical_line`** — `void next_logical_line();`
- **`previous_logical_line`** — `void previous_logical_line();`
- **`beginning_of_line`** — `void beginning_of_line();`
- **`end_of_line`** — `void end_of_line();`
- **`beginning_of_visual_line`** — `void beginning_of_visual_line();`
- **`end_of_visual_line`** — `void end_of_visual_line();`
- **`beginning_of_buffer`** — `void beginning_of_buffer();`
- **`end_of_buffer`** — `void end_of_buffer();`
- **`delete_blank_lines`** — `void delete_blank_lines();`
- **`back_to_indentation`** — `void back_to_indentation();`
- **`delete_indentation`** — `void delete_indentation();`
- **`set_mark_command`** — `void set_mark_command(bool explicit_prefix);`
- **`set_mark`** — `void set_mark(size_t pos);`
- **`activate_mark`** — `void activate_mark();`
- **`deactivate_mark`** — `void deactivate_mark();`
- **`exchange_point_and_mark`** — `void exchange_point_and_mark();`
- **`region_bounds`** — `void region_bounds(size_t *start, size_t *end);`
- **`delete_region_range`** — `void delete_region_range(size_t start, size_t end);`
- **`delete_active_region`** — `void delete_active_region();`
- **`copy_region_as_kill`** — `void copy_region_as_kill();`
- **`kill_line`** — `void kill_line();`
- **`kill_region_range`** — `void kill_region_range(size_t start, size_t end);`
- **`kill_active_region`** — `void kill_active_region();`
- **`yank`** — `void yank();`
- **`duplicate_line`** — `void duplicate_line();`
- **`duplicate_region`** — `void duplicate_region();`
- **`duplicate_dwim`** — `void duplicate_dwim();`
- **`isWordChar`** — `bool isWordChar(uint32_t c);`
- **`beginning_of_word`** — `size_t beginning_of_word(Buffer *buffer, size_t pos);`
- **`end_of_word`** — `size_t end_of_word(Buffer *buffer, size_t pos);`
- **`forward_word`** — `void forward_word();`
- **`backward_word`** — `void backward_word();`
- **`capitalize_word`** — `void capitalize_word();`
- **`downcase_word`** — `void downcase_word();`
- **`upcase_word`** — `void upcase_word();`
- **`forward_paragraph`** — `void forward_paragraph();`
- **`backward_paragraph`** — `void backward_paragraph();`
- **`forward_page`** — `void forward_page();`
- **`backward_page`** — `void backward_page();`
- **`mark_page`** — `void mark_page();`
- **`count_lines_page`** — `void count_lines_page();`
- **`transpose_chars`** — `void transpose_chars();`
- **`transpose_words`** — `void transpose_words();`
- **`transpose_lines`** — `void transpose_lines();`
- **`forward_list`** — `void forward_list();`
- **`backward_list`** — `void backward_list();`
- **`down_list`** — `void down_list();`
- **`scan_sexps`** — `size_t scan_sexps(Buffer *buffer, size_t from, int count);`
- **`forward_sexp`** — `void forward_sexp();`
- **`backward_sexp`** — `void backward_sexp();`
- **`kill_sexp`** — `void kill_sexp();`
- **`mark_sexp`** — `void mark_sexp();`
- **`beginning_of_defun`** — `void beginning_of_defun();`
- **`end_of_defun`** — `void end_of_defun();`
- **`describe_key_interceptor`** — `bool describe_key_interceptor(int key, int action, int mods);`
- **`describe_key_briefly`** — `void describe_key_briefly(void);`

### `faces.h`

- **`font_registry_get`** — `Font *font_registry_get(const char *family, int pixel_size, bool bold, bool italic);`
- **`font_registry_free_all`** — `void font_registry_free_all(void);`
- **`height_to_pixel_size`** — `int height_to_pixel_size(int height_10pt);`
- **`init_faces`** — `void init_faces(void);`
- **`free_faces`** — `void free_faces(void);`
- **`get_face`** — `Face *get_face(int id);`
- **`get_face_font`** — `Font *get_face_font(Face *face);`
- **`get_buffer_face_font`** — `Font *get_buffer_face_font(Buffer *buffer, Face *face);`
- **`prepare_buffer_text_scale`** — `void prepare_buffer_text_scale(Buffer *buffer);`
- **`resolve_face_inheritance`** — `} void resolve_face_inheritance(void);`
- **`get_named_face`** — `Face *get_named_face(const char *name);`
- **`face_id_from_name`** — `int face_id_from_name(const char *name);`
- **`face_description`** — `const char *face_description(const char *name);`
- **`face_at_pos`** — `int face_at_pos(Buffer *buf, size_t pos);`
- **`fontconfig_load_font`** — `Font *fontconfig_load_font(const char *family, int size, bool bold, bool italic);`
- **`parse_color`** — `Color parse_color(const char *str);`
- **`register_dynamic_face`** — `int register_dynamic_face(const char *name, int inherit_from);`
- **`init_face_bindings`** — `void init_face_bindings(void);`
- **`describe_face`** — `void describe_face(void);`

### `fileio.h`

- **`fileio_save_buffer`** — `bool fileio_save_buffer(Buffer *buf, char *err, size_t err_cap);`
- **`init_fileio_bindings`** — `void init_fileio_bindings(void);`

### `frame.h`

- **`create_frame`** — `Frame* create_frame(int x, int y, int width, int height);`
- **`destroy_frame`** — `void destroy_frame(Frame *frame);`
- **`set_frame_position`** — `void set_frame_position(Frame *frame, int x, int y);`
- **`init_frame_bindings`** — `void init_frame_bindings(void);`
- **`frame_char_height`** — `size_t frame_char_height(Frame *frame);`
- **`frame_char_width`** — `size_t frame_char_width(Frame *frame);`
- **`update_frame_resize_mode`** — `void update_frame_resize_mode(Frame *frame);`
- **`make_frame`** — `Frame *make_frame(void);`
- **`delete_frame`** — `bool delete_frame(Frame *frame);`
- **`select_frame`** — `void select_frame(Frame *frame);`
- **`frame_next`** — `Frame *frame_next(Frame *frame);`
- **`frame_prev`** — `Frame *frame_prev(Frame *frame);`
- **`frame_of_window`** — `Frame *frame_of_window(Window *win);`
- **`frame_from_oswin`** — `Frame *frame_from_oswin(ObsWindow *w);`
- **`frame_ring_head`** — `Frame *frame_ring_head(void);`
- **`frame_number`** — `uint64_t frame_number(const Frame *frame);`
- **`live_frame_count`** — `int live_frame_count(void);`

### `fringe.h`

- **`fringe_init`** — `void fringe_init(void);`
- **`fringe_shutdown`** — `void fringe_shutdown(void);`
- **`fringe_define_bitmap`** — `FringeBitmap *fringe_define_bitmap(const char *name, const uint8_t *bits, int height, int width, int period, FringeAlign align, int face_id);`
- **`fringe_lookup_bitmap`** — `FringeBitmap *fringe_lookup_bitmap(Lisp name_sym);`
- **`fringe_destroy_bitmap`** — `void fringe_destroy_bitmap(Lisp name_sym);`
- **`fringe_set_bitmap_face`** — `void fringe_set_bitmap_face(Lisp name_sym, int face_id);`
- **`fringe_resolve_indicator`** — `FringeIndicatorPair fringe_resolve_indicator(struct Buffer *buf, FringeIndicatorKind kind);`
- **`fringe_draw_bitmap`** — `void fringe_draw_bitmap(FringeBitmap *bm, bool is_left, struct Window *win, float line_y, float line_height);`
- **`fringe_draw_pair`** — `void fringe_draw_pair(FringeIndicatorPair pair, bool has_left, bool has_right, struct Window *win, float line_y, float line_height);`
- **`init_fringe_bindings`** — `void init_fringe_bindings(void);`

### `glemax.h`

- **`init_glemax_bindings`** — `void init_glemax_bindings(void);`
- **`glemax_render_frames_once`** — `bool glemax_render_frames_once(void);`

### `lisp.h`

- **`lisp_note_activity`** — `void lisp_note_activity(void);`
- **`lisp_last_activity_time`** — `double lisp_last_activity_time(void);`
- **`lisp_init`** — `void lisp_init(void);`
- **`lisp_shutdown`** — `void lisp_shutdown(void);`
- **`lisp_core_boot`** — `void lisp_core_boot(bool batch);`
- **`lisp_core_shutdown`** — `void lisp_core_shutdown(void);`
- **`lisp_core_is_booted`** — `bool lisp_core_is_booted(void);`
- **`lisp_init_bindings`** — `void lisp_init_bindings(void);`
- **`lisp_install_default_keybindings`** — `void lisp_install_default_keybindings(void);`
- **`lisp_runtime`** — `monad_t *lisp_runtime(void);`
- **`lisp_space`** — `LispSpace *lisp_space(void);`
- **`lisp_batch_mode`** — `bool lisp_batch_mode(void);`
- **`lisp_monad_image`** — `GlemaxMonadImage *lisp_monad_image(void);`
- **`lisp_int`** — `Lisp lisp_int(int64_t n);`
- **`lisp_float`** — `Lisp lisp_float(double x);`
- **`lisp_string`** — `Lisp lisp_string(const char *utf8);`
- **`lisp_string_n`** — `Lisp lisp_string_n(const char *bytes, size_t n);`
- **`lisp_symbol`** — `Lisp lisp_symbol(const char *name);`
- **`lisp_keyword`** — `Lisp lisp_keyword(const char *name);`
- **`lisp_cons`** — `Lisp lisp_cons(Lisp car, Lisp cdr);`
- **`lisp_list2`** — `Lisp lisp_list2(Lisp a, Lisp b);`
- **`lisp_list3`** — `Lisp lisp_list3(Lisp a, Lisp b, Lisp c);`
- **`lisp_list1`** — `Lisp lisp_list1(Lisp a);`
- **`lisp_list4`** — `Lisp lisp_list4(Lisp a, Lisp b, Lisp c, Lisp d);`
- **`lisp_list5`** — `Lisp lisp_list5(Lisp a, Lisp b, Lisp c, Lisp d, Lisp e);`
- **`lisp_list_n`** — `Lisp lisp_list_n(Lisp first, ...);`
- **`lisp_intern_host_ref`** — `Lisp lisp_intern_host_ref(const char *type_name, void *pointer, uint64_t generation);`
- **`lisp_true_p`** — `bool lisp_true_p(Lisp v);`
- **`lisp_nil_p`** — `bool lisp_nil_p(Lisp v);`
- **`lisp_is_int`** — `bool lisp_is_int(Lisp v);`
- **`lisp_is_float`** — `bool lisp_is_float(Lisp v);`
- **`lisp_is_number`** — `bool lisp_is_number(Lisp v);`
- **`lisp_is_string`** — `bool lisp_is_string(Lisp v);`
- **`lisp_is_symbol`** — `bool lisp_is_symbol(Lisp v);`
- **`lisp_is_cons`** — `bool lisp_is_cons(Lisp v);`
- **`lisp_is_procedure`** — `bool lisp_is_procedure(Lisp v);`
- **`lisp_is_host_ref`** — `bool lisp_is_host_ref(Lisp v, const char *type_name);`
- **`lisp_is_keyword`** — `bool lisp_is_keyword(Lisp v);`
- **`lisp_is_vector`** — `bool lisp_is_vector(Lisp v);`
- **`lisp_is_unsigned_integer`** — `bool lisp_is_unsigned_integer(Lisp v, uint64_t minimum, uint64_t maximum);`
- **`lisp_car`** — `Lisp lisp_car(Lisp v);`
- **`lisp_cdr`** — `Lisp lisp_cdr(Lisp v);`
- **`lisp_car_borrowed`** — `Lisp lisp_car_borrowed(Lisp v);`
- **`lisp_cdr_borrowed`** — `Lisp lisp_cdr_borrowed(Lisp v);`
- **`lisp_list_nth`** — `Lisp lisp_list_nth(Lisp list, size_t index);`
- **`lisp_c_int`** — `int64_t lisp_c_int(Lisp v);`
- **`lisp_c_double`** — `double lisp_c_double(Lisp v);`
- **`lisp_c_string`** — `const char *lisp_c_string(Lisp v);`
- **`lisp_symbol_name`** — `const char *lisp_symbol_name(Lisp v);`
- **`lisp_string_length`** — `size_t lisp_string_length(Lisp v);`
- **`lisp_c_string_length`** — `size_t lisp_c_string_length(Lisp v);`
- **`lisp_c_string_ref`** — `Lisp lisp_c_string_ref(Lisp v, size_t index);`
- **`lisp_c_vector_length`** — `size_t lisp_c_vector_length(Lisp v);`
- **`lisp_c_vector_ref`** — `Lisp lisp_c_vector_ref(Lisp v, size_t index);`
- **`lisp_eq`** — `bool lisp_eq(Lisp a, Lisp b);`
- **`lisp_equal`** — `bool lisp_equal(Lisp a, Lisp b);`
- **`lisp_equal_p`** — `Lisp lisp_equal_p(Lisp a, Lisp b);`
- **`lisp_procedure_p`** — `Lisp lisp_procedure_p(Lisp v);`
- **`lisp_integer_p`** — `Lisp lisp_integer_p(Lisp v);`
- **`lisp_real_p`** — `Lisp lisp_real_p(Lisp v);`
- **`lisp_list_p`** — `Lisp lisp_list_p(Lisp v);`
- **`lisp_symbol_to_string`** — `Lisp lisp_symbol_to_string(Lisp symbol);`
- **`lisp_keyword_to_symbol`** — `Lisp lisp_keyword_to_symbol(Lisp keyword);`
- **`lisp_caar`** — `Lisp lisp_caar(Lisp v);`
- **`lisp_cadr`** — `Lisp lisp_cadr(Lisp v);`
- **`lisp_caddr`** — `Lisp lisp_caddr(Lisp v);`
- **`lisp_cddr`** — `Lisp lisp_cddr(Lisp v);`
- **`lisp_length`** — `size_t lisp_length(Lisp list);`
- **`lisp_list_copy`** — `Lisp lisp_list_copy(Lisp list);`
- **`lisp_append`** — `Lisp lisp_append(Lisp lists);`
- **`lisp_reverse`** — `Lisp lisp_reverse(Lisp list);`
- **`lisp_memq`** — `Lisp lisp_memq(Lisp item, Lisp list);`
- **`lisp_member`** — `Lisp lisp_member(Lisp item, Lisp list);`
- **`lisp_assq`** — `Lisp lisp_assq(Lisp key, Lisp alist);`
- **`lisp_acons`** — `Lisp lisp_acons(Lisp key, Lisp value, Lisp alist);`
- **`lisp_assq_remove_x`** — `Lisp lisp_assq_remove_x(Lisp alist, Lisp key);`
- **`lisp_delq`** — `Lisp lisp_delq(Lisp item, Lisp list);`
- **`lisp_delete`** — `Lisp lisp_delete(Lisp item, Lisp list);`
- **`lisp_set_cdr_x`** — `void lisp_set_cdr_x(Lisp pair, Lisp cdr);`
- **`lisp_from_bool`** — `Lisp lisp_from_bool(bool value);`
- **`lisp_from_int`** — `Lisp lisp_from_int(int value);`
- **`lisp_from_long`** — `Lisp lisp_from_long(long value);`
- **`lisp_from_size_t`** — `Lisp lisp_from_size_t(size_t value);`
- **`lisp_from_ssize_t`** — `Lisp lisp_from_ssize_t(int64_t value);`
- **`lisp_from_uint32`** — `Lisp lisp_from_uint32(uint32_t value);`
- **`lisp_from_uint64`** — `Lisp lisp_from_uint64(uint64_t value);`
- **`lisp_from_double`** — `Lisp lisp_from_double(double value);`
- **`lisp_from_char`** — `Lisp lisp_from_char(int value);`
- **`lisp_from_locale_string`** — `Lisp lisp_from_locale_string(const char *value);`
- **`lisp_from_utf8_string`** — `Lisp lisp_from_utf8_string(const char *value);`
- **`lisp_from_locale_symbol`** — `Lisp lisp_from_locale_symbol(const char *value);`
- **`lisp_from_utf8_symbol`** — `Lisp lisp_from_utf8_symbol(const char *value);`
- **`lisp_from_symbol`** — `Lisp lisp_from_symbol(const char *value);`
- **`lisp_to_int`** — `int lisp_to_int(Lisp value);`
- **`lisp_to_long`** — `long lisp_to_long(Lisp value);`
- **`lisp_to_size_t`** — `size_t lisp_to_size_t(Lisp value);`
- **`lisp_to_ssize_t`** — `int64_t lisp_to_ssize_t(Lisp value);`
- **`lisp_to_uint32`** — `uint32_t lisp_to_uint32(Lisp value);`
- **`lisp_to_uint64`** — `uint64_t lisp_to_uint64(Lisp value);`
- **`lisp_to_bool`** — `bool lisp_to_bool(Lisp value);`
- **`lisp_to_double`** — `double lisp_to_double(Lisp value);`
- **`lisp_to_locale_string`** — `char *lisp_to_locale_string(Lisp value);`
- **`lisp_to_utf8_string`** — `char *lisp_to_utf8_string(Lisp value);`
- **`lisp_substring`** — `Lisp lisp_substring(Lisp value, Lisp start, Lisp end);`
- **`lisp_ref`** — `void lisp_ref(Lisp *slot, Lisp v);`
- **`lisp_unref`** — `void lisp_unref(Lisp *slot);`
- **`lisp_own`** — `Lisp lisp_own(Lisp v);`
- **`lisp_drop`** — `void lisp_drop(Lisp *v);`
- **`lisp_throw`** — `void lisp_throw(const char *key, Lisp data);`
- **`lisp_errorf`** — `void lisp_errorf(const char *subr, const char *fmt, ...);`
- **`lisp_wrong_type_arg`** — `void lisp_wrong_type_arg(const char *subr, int argno, Lisp value);`
- **`lisp_misc_error`** — `void lisp_misc_error(const char *subr, const char *message, Lisp irritants);`
- **`lisp_error`** — `void lisp_error(Lisp key, const char *subr, const char *message, Lisp irritants, ...);`
- **`lisp_throw_value`** — `void lisp_throw_value(Lisp key, Lisp data);`
- **`lisp_out_of_range`** — `void lisp_out_of_range(const char *subr, Lisp value);`
- **`lisp_error_message`** — `char *lisp_error_message(void);`
- **`lisp_eval_string_protected`** — `char *lisp_eval_string_protected(const char *script, Lisp *result);`
- **`lisp_call_protected`** — `char *lisp_call_protected(Lisp proc, size_t argc, const Lisp *argv, Lisp *result);`
- **`lisp_report_runtime_callback_error`** — `void lisp_report_runtime_callback_error(const char *callback_name, const char *message);`
- **`lisp_define_procedure`** — `void lisp_define_procedure(const char *name, size_t min_arity, size_t max_arity, LispPrimitive fn, void *context, const char *doc);`
- **`lisp_define_variable`** — `void lisp_define_variable(const char *name, Lisp value, const char *doc);`
- **`lisp_define_variable_cached`** — `void lisp_define_variable_cached(LispBindingCache *cache, const char *name, Lisp value, const char *doc);`
- **`lisp_c_define`** — `void lisp_c_define(const char *name, Lisp value);`
- **`lisp_c_define_cached`** — `void lisp_c_define_cached(LispBindingCache *cache, const char *name, Lisp value);`
- **`lisp_c_lookup`** — `Lisp lisp_c_lookup(const char *name);`
- **`lisp_variable_ref`** — `Lisp lisp_variable_ref(Lisp variable);`
- **`lisp_variable_bound_p`** — `Lisp lisp_variable_bound_p(Lisp variable);`
- **`lisp_variable_set_x`** — `void lisp_variable_set_x(Lisp variable, Lisp value);`
- **`lisp_c_define_gsubr_raw`** — `void lisp_c_define_gsubr_raw(const char *name, int required, int optional, int rest, void *procedure);`
- **`lisp_call_c_primitive`** — `Lisp lisp_call_c_primitive(void *procedure, int required, int optional, int rest, size_t argc, const Lisp *argv);`
- **`lisp_c_define_gsubr_raw`** — `lisp_c_define_gsubr_raw((name), (required), (optional), (rest), \ (void *)(uintptr_t)(procedure)) Lisp lisp_lookup(const char *name, bool *found);`
- **`lisp_symbol_value`** — `Lisp lisp_symbol_value(Lisp sym, bool *found);`
- **`lisp_set_value`** — `void lisp_set_value(Lisp sym, Lisp value);`
- **`lisp_call`** — `Lisp lisp_call(Lisp proc, size_t argc, const Lisp *argv);`
- **`lisp_call_named`** — `Lisp lisp_call_named(const char *name, size_t argc, const Lisp *argv);`
- **`lisp_run_hook`** — `void lisp_run_hook(const char *name, size_t argc, const Lisp *argv);`
- **`lisp_run_hook1`** — `void lisp_run_hook1(const char *name, Lisp arg);`
- **`lisp_call_0`** — `Lisp lisp_call_0(Lisp proc);`
- **`lisp_call_1`** — `Lisp lisp_call_1(Lisp proc, Lisp a);`
- **`lisp_call_3`** — `Lisp lisp_call_3(Lisp proc, Lisp a, Lisp b, Lisp c);`
- **`lisp_apply_0`** — `Lisp lisp_apply_0(Lisp proc, Lisp args);`
- **`lisp_hash_map_to_list`** — `Lisp lisp_hash_map_to_list(Lisp procedure, Lisp table);`
- **`lisp_definition_count`** — `size_t lisp_definition_count(void);`
- **`lisp_definition_name`** — `const char *lisp_definition_name(size_t index);`
- **`lisp_definition_generation`** — `uint64_t lisp_definition_generation(void);`
- **`lisp_definition_is_function_name`** — `bool lisp_definition_is_function_name(const char *name);`
- **`lisp_definition_is_command`** — `bool lisp_definition_is_command(size_t index);`
- **`lisp_mark_interactive_procedure`** — `void lisp_mark_interactive_procedure(Lisp procedure, const char *name);`
- **`lisp_lookup_definition_is_command`** — `bool lisp_lookup_definition_is_command(const char *name);`
- **`lisp_lookup_canonical_command`** — `Lisp lisp_lookup_canonical_command(const char *name, bool *found);`
- **`lisp_command_names`** — `Lisp lisp_command_names(void);`
- **`lisp_set_property`** — `void lisp_set_property(Lisp obj, const char *key, Lisp value);`
- **`lisp_property`** — `Lisp lisp_property(Lisp obj, const char *key, bool *found);`
- **`lisp_forget_properties`** — `void lisp_forget_properties(Lisp obj);`
- **`lisp_write_to_string`** — `char *lisp_write_to_string(Lisp v);`
- **`lisp_display_to_string`** — `char *lisp_display_to_string(Lisp v);`
- **`lisp_get_bool`** — `bool lisp_get_bool(const char *name, bool default_value);`
- **`lisp_hot_bool`** — `bool lisp_hot_bool(LispHotBool name);`
- **`lisp_get_size_t`** — `size_t lisp_get_size_t(const char *name, size_t default_value);`
- **`lisp_get_int`** — `int lisp_get_int(const char *name, int default_value);`
- **`lisp_prime_hot_scalar_cache`** — `void lisp_prime_hot_scalar_cache(void);`
- **`lisp_hot_scalar_update`** — `void lisp_hot_scalar_update(const char *name, Lisp value);`
- **`lisp_reset_scalar_read_profile`** — `void lisp_reset_scalar_read_profile(void);`
- **`lisp_scalar_reflection_reads`** — `uint64_t lisp_scalar_reflection_reads(void);`
- **`lisp_get_float`** — `float lisp_get_float(const char *name, float default_value);`
- **`lisp_get_string`** — `char *lisp_get_string(const char *name, const char *default_value);`
- **`foreign_lifetime_register`** — `uint64_t foreign_lifetime_register(void *ptr);`
- **`foreign_lifetime_unregister`** — `void foreign_lifetime_unregister(void *ptr, uint64_t generation);`
- **`foreign_lifetime_is_live`** — `bool foreign_lifetime_is_live(const void *ptr, uint64_t generation);`
- **`lisp_unwrap_host`** — `void *lisp_unwrap_host(const char *type_name, Lisp v);`
- **`call_interactively`** — `Lisp call_interactively(Lisp proc);`
- **`call_interactively_monad`** — `void call_interactively_monad(monad_value_t *proc);`
- **`call_interactively_monad_named`** — `void call_interactively_monad_named(monad_value_t *proc, const char *command_name);`
- **`init_interactive_system`** — `void init_interactive_system(void);`
- **`lisp_keymap_bind_monad_value`** — `bool lisp_keymap_bind_monad_value(const char *notation, monad_value_t *proc);`
- **`lisp_register_native_command`** — `void lisp_register_native_command(const char *name, LispNativeCommandAction action);`
- **`lisp_native_command_action`** — `bool lisp_native_command_action(const char *name, LispNativeCommandAction *action);`
- **`lisp_run_native_command`** — `void lisp_run_native_command(LispNativeCommandAction action);`
- **`finish_command`** — `void finish_command(const char *name, const char *spec, const char *doc);`
- **`lisp_proc_name`** — `char *lisp_proc_name(Lisp proc);`
- **`lisp_is_proc_named`** — `bool lisp_is_proc_named(Lisp proc, const char *name);`
- **`monad_value_for_scheme_proc`** — `monad_value_t *monad_value_for_scheme_proc(Lisp proc);`
- **`scheme_proc_for_monad_value`** — `Lisp scheme_proc_for_monad_value(monad_value_t *value);`
- **`call_scheme_procedure`** — `void call_scheme_procedure(const char *name);`
- **`run_scheme_hook`** — `void run_scheme_hook(const char *name);`
- **`run_scheme_hook1`** — `void run_scheme_hook1(const char *name, Lisp arg);`
- **`lisp_reset_hook_hotpath_profile`** — `void lisp_reset_hook_hotpath_profile(void);`
- **`lisp_post_self_insert_fast_skips`** — `uint64_t lisp_post_self_insert_fast_skips(void);`
- **`lisp_reset_interactive_hotpath_profile`** — `void lisp_reset_interactive_hotpath_profile(void);`
- **`lisp_interactive_proc_fast_writes`** — `uint64_t lisp_interactive_proc_fast_writes(void);`
- **`lisp_interactive_dispatch_name_cache_hits`** — `uint64_t lisp_interactive_dispatch_name_cache_hits(void);`
- **`lisp_setq_impl`** — `Lisp lisp_setq_impl(Lisp symbol, Lisp value);`
- **`lisp_cached_symbol`** — `Lisp lisp_cached_symbol(Lisp *slot, const char *name);`
- **`clip_to_bounds`** — `int clip_to_bounds(int lower, int num, int upper);`
- **`preload_themes`** — `void preload_themes(void);`
- **`eval_last_sexp`** — `void eval_last_sexp(void);`
- **`eval_region`** — `void eval_region(void);`
- **`eval_buffer`** — `void eval_buffer(void);`
- **`lisp_eval_and_print`** — `void lisp_eval_and_print(const char *expr);`
- **`lisp_monad_eval`** — `bool lisp_monad_eval(const char *source);`
- **`lisp_eval_monad_expression`** — `void lisp_eval_monad_expression(const char *source);`
- **`lisp_monad_eval_quiet`** — `bool lisp_monad_eval_quiet(const char *source);`
- **`lisp_load_monad_file`** — `bool lisp_load_monad_file(const char *path);`
- **`lisp_reload_monad_file`** — `bool lisp_reload_monad_file(const char *path);`
- **`window_arg`** — `Window *window_arg(const char *subr, int argno, Lisp obj);`
- **`get_or_make_buffer_object`** — `Lisp get_or_make_buffer_object(Buffer *buffer);`
- **`buffer_p`** — `Lisp buffer_p(Lisp object);`
- **`lisp_to_buffer`** — `Buffer *lisp_to_buffer(Lisp object);`
- **`buffer_from_lisp_checked`** — `Buffer *buffer_from_lisp_checked(Lisp object);`
- **`buffer_live_object_p`** — `bool buffer_live_object_p(Lisp object);`
- **`init_buffer_type`** — `void init_buffer_type(const char *name);`
- **`forget_buffer_object`** — `void forget_buffer_object(Buffer *buffer);`
- **`get_or_make_window_object`** — `Lisp get_or_make_window_object(Window *window);`
- **`window_p`** — `Lisp window_p(Lisp object);`
- **`lisp_to_window`** — `Window *lisp_to_window(Lisp object);`
- **`window_live_object_p`** — `bool window_live_object_p(Lisp object);`
- **`init_window_type`** — `void init_window_type(const char *name);`
- **`forget_window_object`** — `void forget_window_object(Window *window);`
- **`lisp_make_foreign_object_type`** — `Lisp lisp_make_foreign_object_type(Lisp name, Lisp slots, void (*finalizer)(Lisp));`
- **`lisp_make_foreign_object_1`** — `Lisp lisp_make_foreign_object_1(Lisp type, void *slot0);`
- **`lisp_make_foreign_object_2`** — `Lisp lisp_make_foreign_object_2(Lisp type, void *slot0, void *slot1);`
- **`lisp_foreign_object_ref`** — `void *lisp_foreign_object_ref(Lisp object, size_t slot);`
- **`lisp_foreign_object_is_type`** — `bool lisp_foreign_object_is_type(Lisp object, Lisp type);`
- **`lisp_assert_foreign_object_type`** — `void lisp_assert_foreign_object_type(Lisp type, Lisp object);`
- **`lisp_gc_protect_object`** — `void lisp_gc_protect_object(Lisp object);`
- **`lisp_gc_unprotect_object`** — `void lisp_gc_unprotect_object(Lisp object);`
- **`lisp_current_module`** — `Lisp lisp_current_module(void);`
- **`lisp_module_variable`** — `Lisp lisp_module_variable(Lisp module, Lisp symbol);`
- **`lisp_c_module_define`** — `void lisp_c_module_define(Lisp module, const char *name, Lisp value);`
- **`lisp_object_property`** — `Lisp lisp_object_property(Lisp object, Lisp property);`
- **`lisp_procedure_property`** — `Lisp lisp_procedure_property(Lisp procedure, Lisp property);`
- **`lisp_procedure_name`** — `Lisp lisp_procedure_name(Lisp procedure);`
- **`lisp_open_output_string`** — `Lisp lisp_open_output_string(void);`
- **`lisp_get_output_string`** — `Lisp lisp_get_output_string(Lisp port);`
- **`lisp_close_port`** — `void lisp_close_port(Lisp port);`
- **`lisp_display`** — `void lisp_display(Lisp value, Lisp port);`
- **`lisp_write`** — `void lisp_write(Lisp value, Lisp port);`
- **`lisp_simple_format`** — `Lisp lisp_simple_format(Lisp port, Lisp format, Lisp args);`
- **`lisp_eval_value`** — `Lisp lisp_eval_value(Lisp expression);`
- **`lisp_c_eval_string`** — `Lisp lisp_c_eval_string(const char *source);`
- **`lisp_c_primitive_load`** — `Lisp lisp_c_primitive_load(Lisp path);`
- **`lisp_object_to_string`** — `Lisp lisp_object_to_string(Lisp value, Lisp ignored);`
- **`lisp_c_public_ref`** — `Lisp lisp_c_public_ref(const char *module, const char *name);`
- **`lisp_procedure_documentation`** — `Lisp lisp_procedure_documentation(Lisp procedure);`
- **`lisp_set_procedure_property_x`** — `void lisp_set_procedure_property_x(Lisp procedure, Lisp property, Lisp value);`
- **`lisp_make_hash_table`** — `Lisp lisp_make_hash_table(Lisp size);`
- **`lisp_hashq_ref`** — `Lisp lisp_hashq_ref(Lisp table, Lisp key, Lisp fallback);`
- **`lisp_hashq_set_x`** — `void lisp_hashq_set_x(Lisp table, Lisp key, Lisp value);`
- **`lisp_from_uintptr_t`** — `Lisp lisp_from_uintptr_t(uintptr_t value);`
- **`lisp_gc_stats`** — `Lisp lisp_gc_stats(void);`
- **`lisp_gc`** — `void lisp_gc(void);`
- **`lisp_c_hook_add`** — `void lisp_c_hook_add(void *hook, void *body, void *data, int flags);`
- **`lisp_c_catch`** — `Lisp lisp_c_catch(Lisp tag, Lisp (*body)(void *), void *data, ...);`
- **`lisp_internal_catch`** — `Lisp lisp_internal_catch(Lisp tag, Lisp (*body)(void *), void *data, ...);`
- **`eval_string_body`** — `Lisp eval_string_body(void *data);`
- **`error_handler`** — `Lisp error_handler(void *data, Lisp key, Lisp args);`

### `lisp_internal.h`

- **`lisp_clear_call_arity_diagnostic`** — `void lisp_clear_call_arity_diagnostic(void);`
- **`lisp_take_call_arity_diagnostic`** — `bool lisp_take_call_arity_diagnostic(size_t *actual, size_t *minimum, size_t *maximum);`
- **`lisp_take_error`** — `char *lisp_take_error(void);`
- **`lisp_vec_push`** — `void lisp_vec_push(LispVec *vec, Lisp owned_item);`
- **`lisp_vec_free`** — `void lisp_vec_free(LispVec *vec);`
- **`lisp_vec_to_list`** — `Lisp lisp_vec_to_list(LispVec *vec);`
- **`lisp_vec_to_list_tail`** — `Lisp lisp_vec_to_list_tail(LispVec *vec, Lisp tail);`
- **`lisp_sb_init`** — `void lisp_sb_init(StrBuf *sb);`
- **`lisp_sb_append_n`** — `void lisp_sb_append_n(StrBuf *sb, const char *bytes, size_t n);`
- **`lisp_sb_append`** — `void lisp_sb_append(StrBuf *sb, const char *text);`
- **`lisp_sb_printf`** — `void lisp_sb_printf(StrBuf *sb, const char *fmt, ...);`
- **`lisp_sb_free`** — `void lisp_sb_free(StrBuf *sb);`
- **`lisp_write_repr`** — `void lisp_write_repr(Lisp v, StrBuf *sb, bool display, int depth);`
- **`lisp_wrap_port`** — `Lisp lisp_wrap_port(LispPort *port);`
- **`lisp_port_from_lisp`** — `LispPort *lisp_port_from_lisp(Lisp v);`
- **`lisp_port_write`** — `void lisp_port_write(LispPort *port, const char *bytes, size_t n);`
- **`lisp_current_output_port`** — `LispPort *lisp_current_output_port(void);`
- **`lisp_set_current_output_port`** — `void lisp_set_current_output_port(LispPort *port);`
- **`lisp_current_input_port`** — `LispPort *lisp_current_input_port(void);`
- **`lisp_set_current_input_port`** — `void lisp_set_current_input_port(LispPort *port);`
- **`lisp_ports_bootstrap`** — `void lisp_ports_bootstrap(void);`
- **`lisp_open_input_string_port`** — `Lisp lisp_open_input_string_port(Lisp source);`
- **`lisp_open_output_string_port`** — `Lisp lisp_open_output_string_port(void);`
- **`lisp_open_output_file_port`** — `Lisp lisp_open_output_file_port(const char *path);`
- **`lisp_open_input_file_port`** — `Lisp lisp_open_input_file_port(const char *path);`
- **`lisp_open_input_pipe_port`** — `Lisp lisp_open_input_pipe_port(const char *command);`
- **`lisp_input_port_p`** — `bool lisp_input_port_p(Lisp value);`
- **`lisp_read_char_from_port`** — `Lisp lisp_read_char_from_port(Lisp value, bool *eof);`
- **`lisp_read_datum_from_port`** — `Lisp lisp_read_datum_from_port(Lisp value, bool *eof);`
- **`lisp_read_line_from_port`** — `Lisp lisp_read_line_from_port(Lisp value, bool *eof);`
- **`reader_init_string`** — `void reader_init_string(Reader *r, const char *text);`
- **`reader_init_port`** — `void reader_init_port(Reader *r, LispPort *port);`
- **`reader_read`** — `Lisp reader_read(Reader *r, bool *eof);`
- **`lisp_read_all`** — `Lisp lisp_read_all(const char *text);`
- **`lisp_reader_at_eof`** — `bool lisp_reader_at_eof(Reader *r);`
- **`lisp_list1`** — `Lisp lisp_list1(Lisp a);`
- **`lisp_record_definition`** — `void lisp_record_definition(const char *name, monad_dynamic_binding_t *binding, Lisp procedure);`
- **`lisp_define_global_procedure_value`** — `void lisp_define_global_procedure_value(const char *name, Lisp proc);`
- **`lisp_core_boot`** — `void lisp_core_boot(bool batch);`
- **`lisp_core_shutdown`** — `void lisp_core_shutdown(void);`
- **`lisp_image_lookup_cache_clear`** — `void lisp_image_lookup_cache_clear(void);`
- **`lisp_image_lookup_cache_invalidate`** — `void lisp_image_lookup_cache_invalidate(void);`
- **`lisp_list_to_vec`** — `void lisp_list_to_vec(Lisp list, LispVec *out);`

### `marker.h`

- **`marker_create`** — `Marker *marker_create(void);`
- **`marker_destroy`** — `void marker_destroy(Marker *marker);`
- **`marker_detach`** — `void marker_detach(Marker *marker);`
- **`marker_detach_buffer`** — `void marker_detach_buffer(Buffer *buffer);`
- **`marker_set`** — `void marker_set(Marker *marker, Buffer *buffer, size_t position);`
- **`marker_adjust_insert`** — `void marker_adjust_insert(Buffer *buffer, size_t pos, size_t count);`
- **`marker_adjust_delete`** — `void marker_adjust_delete(Buffer *buffer, size_t start, size_t end);`
- **`marker_reap_finalized`** — `void marker_reap_finalized(void);`
- **`get_or_make_marker_object`** — `Lisp get_or_make_marker_object(Marker *marker);`
- **`lisp_is_marker`** — `bool lisp_is_marker(Lisp obj);`
- **`lisp_to_marker_checked`** — `Marker *lisp_to_marker_checked(Lisp obj);`
- **`init_marker_bindings`** — `void init_marker_bindings(void);`

### `minibuf.h`

- **`read_from_minibuffer_with_completion_display`** — scopes a completion presentation mode to one minibuffer read, so variable marginalia remains active for the full interactive completion session.
- **`add_to_history`** — `void add_to_history(Lisp caller_func, const char *value);`
- **`get_history_element`** — `char* get_history_element(Lisp caller_func, int offset);`
- **`get_history_position`** — `int get_history_position(Lisp caller_func);`
- **`set_history_position`** — `void set_history_position(Lisp caller_func, int pos);`
- **`get_minibuffer_contents`** — `char *get_minibuffer_contents();`
- **`read_from_minibuffer`** — `char *read_from_minibuffer(const char *prompt, const char *initial_contents, Lisp hist);`
- **`read_from_minibuffer_internal`** — `char *read_from_minibuffer_internal(const char *prompt, const char *initial_contents, Lisp hist);`
- **`read_from_minibuffer_with_completion`** — `char *read_from_minibuffer_with_completion(const char *prompt, const char *initial_contents, Lisp collection, Lisp predicate, Lisp hist);`
- **`get_current_message`** — `char *get_current_message(void);`
- **`restore_message`** — `void restore_message(const char *saved);`
- **`execute_extended_command`** — `void execute_extended_command(void);`
- **`eval_expression`** — `void eval_expression(void);`
- **`activate_minibuffer`** — `void activate_minibuffer(void);`
- **`deactivate_minibuffer`** — `void deactivate_minibuffer(void);`
- **`keyboard_quit`** — `void keyboard_quit(void);`
- **`clear_minibuffer_message`** — `void clear_minibuffer_message(void);`
- **`minibuffer_complete`** — `void minibuffer_complete(void);`
- **`minibuffer_complete_and_exit`** — `void minibuffer_complete_and_exit(void);`
- **`init_minibuf_bindings`** — `void init_minibuf_bindings(void);`
- **`message`** — `void message(const char *format, ...);`
- **`message_with_text_property`** — `void message_with_text_property(const char *text, Lisp prop, Lisp value);`
- **`message_for`** — `void message_for(double seconds, const char *format, ...);`
- **`recursive_edit`** — `void recursive_edit(void);`
- **`exit_recursive_edit`** — `void exit_recursive_edit(void);`

### `modeline.h`

- **`format_mode_line`** — `ModeLineText format_mode_line(Window *win);`
- **`free_mode_line_text`** — `void free_mode_line_text(ModeLineText *line);`
- **`modeline_frame_tick`** — `void modeline_frame_tick(void);`
- **`modeline_fps_value`** — `float modeline_fps_value(void);`

### `monad_editor.h`

- **`init_glemax_monad_bindings`** — `void init_glemax_monad_bindings(MonadEditorState *state);`

### `monad_host.h`

- **`glemax_monad_open`** — `int glemax_monad_open(GlemaxMonadHost *host, monad_error_t *error);`
- **`glemax_monad_close`** — `int glemax_monad_close(GlemaxMonadHost *host, monad_error_t *error);`
- **`glemax_monad_space`** — `monad_object_space_t *glemax_monad_space(GlemaxMonadHost *host);`
- **`glemax_monad_load_string`** — `int glemax_monad_load_string( GlemaxMonadHost *host, const char *source_name, const char *source, monad_source_result_t **result, monad_error_t *error);`
- **`glemax_monad_load_file`** — `int glemax_monad_load_file( GlemaxMonadHost *host, const char *path, monad_source_result_t **result, monad_error_t *error);`
- **`glemax_monad_find_i64`** — `int glemax_monad_find_i64( GlemaxMonadHost *host, const char *name, monad_i64_function_t *function, monad_error_t *error);`
- **`glemax_monad_i64_procedure`** — `monad_value_t *glemax_monad_i64_procedure( GlemaxMonadHost *host, const char *name, monad_error_t *error);`
- **`glemax_monad_define_i64_procedure`** — `int glemax_monad_define_i64_procedure( GlemaxMonadHost *host, const char *source_name, const char *binding_name, const char *docstring, monad_error_t *error);`

### `monad_image.h`

- **`glemax_monad_image_publish_i64_query`** — `bool glemax_monad_image_publish_i64_query( GlemaxMonadImage *image, const char *name, int64_t (*query)(void));`
- **`glemax_monad_image_reset_primitive_call_count`** — `void glemax_monad_image_reset_primitive_call_count(GlemaxMonadImage *image);`
- **`glemax_monad_image_primitive_call_count`** — `uint64_t glemax_monad_image_primitive_call_count(const GlemaxMonadImage *image);`
- **`glemax_monad_image_open`** — `GlemaxMonadImage *glemax_monad_image_open(void);`
- **`glemax_monad_image_close`** — `void glemax_monad_image_close(GlemaxMonadImage *image);`
- **`glemax_monad_image_eval`** — `bool glemax_monad_image_eval(GlemaxMonadImage *image, const char *source);`
- **`glemax_monad_image_eval_quiet`** — `bool glemax_monad_image_eval_quiet(GlemaxMonadImage *image, const char *source);`
- **`glemax_monad_image_last_diagnostic`** — `const char *glemax_monad_image_last_diagnostic( const GlemaxMonadImage *image);`
- **`glemax_monad_image_load_file`** — `bool glemax_monad_image_load_file(GlemaxMonadImage *image, const char *path);`
- **`glemax_monad_image_binding_value`** — `bool glemax_monad_image_binding_value(GlemaxMonadImage *image, const char *name, Lisp *value);`
- **`glemax_monad_image_binding_set`** — `bool glemax_monad_image_binding_set(GlemaxMonadImage *image, const char *name, Lisp value);`
- **`glemax_monad_image_rehome_value`** — `Lisp glemax_monad_image_rehome_value(GlemaxMonadImage *image, Lisp value);`
- **`glemax_monad_image_binding_scalar`** — `bool glemax_monad_image_binding_scalar( GlemaxMonadImage *image, const char *name, const void **address, size_t *size, int *kind);`
- **`glemax_monad_image_binding_exists`** — `bool glemax_monad_image_binding_exists(GlemaxMonadImage *image, const char *name);`
- **`glemax_monad_image_binding_is_bound_fast`** — `bool glemax_monad_image_binding_is_bound_fast(GlemaxMonadImage *image, const char *name);`
- **`glemax_monad_image_reset_binding_enumeration_count`** — `void glemax_monad_image_reset_binding_enumeration_count(void);`
- **`glemax_monad_image_binding_enumeration_count`** — `uint64_t glemax_monad_image_binding_enumeration_count(void);`
- **`glemax_monad_image_documentation`** — `const char *glemax_monad_image_documentation(const GlemaxMonadImage *image, const char *name);`
- **`glemax_monad_image_documentation_count`** — `size_t glemax_monad_image_documentation_count(const GlemaxMonadImage *image);`
- **`glemax_monad_image_documentation_generation`** — `uint64_t glemax_monad_image_documentation_generation( const GlemaxMonadImage *image);`
- **`glemax_monad_image_documentation_name`** — `const char *glemax_monad_image_documentation_name( const GlemaxMonadImage *image, size_t index);`
- **`glemax_monad_image_function_count`** — `size_t glemax_monad_image_function_count(const GlemaxMonadImage *image);`
- **`glemax_monad_image_function_name`** — `const char *glemax_monad_image_function_name(const GlemaxMonadImage *image, size_t index);`
- **`glemax_monad_image_publish_primitive`** — `bool glemax_monad_image_publish_primitive( GlemaxMonadImage *image, const char *name, int required, int optional, int rest, void *procedure);`

### `mouse_wheel.h`

- **`mouse_wheel_take_lines`** — `static inline int mouse_wheel_take_lines(double *remainder, double yoffset) { if (!remainder || !isfinite(yoffset)) return 0;`

### `paren.h`

- **`init_paren_bindings`** — `void init_paren_bindings(void);`
- **`run_show_paren_native`** — `void run_show_paren_native(void);`
- **`clear_show_paren_native`** — `void clear_show_paren_native(void);`
- **`show_paren_native_enabled`** — `bool show_paren_native_enabled(void);`
- **`update_show_paren_native`** — `void update_show_paren_native(void);`
- **`show_paren_reset_profile`** — `void show_paren_reset_profile(void);`
- **`show_paren_fast_skips`** — `uint64_t show_paren_fast_skips(void);`

### `rope.h`

- **`rope_new`** — `rope_t *rope_new(void);`
- **`rope_new_from_str`** — `rope_t *rope_new_from_str(const char *str, size_t len);`
- **`rope_free`** — `void rope_free(rope_t *rope);`
- **`utf8_decode`** — `uint32_t utf8_decode(const char *str, size_t len, size_t *bytes_read);`
- **`utf8_encode`** — `size_t utf8_encode(uint32_t codepoint, char *out);`
- **`rope_byte_length`** — `size_t rope_byte_length(const rope_t *rope);`
- **`rope_char_length`** — `size_t rope_char_length(const rope_t *rope);`
- **`rope_stats`** — `rope_stats_t rope_stats(const rope_t *rope);`
- **`rope_char_at`** — `uint32_t rope_char_at(const rope_t *rope, size_t char_pos);`
- **`rope_char_to_byte`** — `size_t rope_char_to_byte(const rope_t *rope, size_t char_pos);`
- **`rope_byte_to_char`** — `size_t rope_byte_to_char(const rope_t *rope, size_t byte_pos);`
- **`rope_copy_bytes`** — `size_t rope_copy_bytes(const rope_t *rope, size_t byte_start, size_t byte_len, char *buf, size_t bufsize);`
- **`rope_copy_chars`** — `size_t rope_copy_chars(const rope_t *rope, size_t char_start, size_t char_len, char *buf, size_t bufsize);`
- **`rope_insert_bytes`** — `rope_t *rope_insert_bytes(rope_t *rope, size_t byte_pos, const char *str, size_t len);`
- **`rope_insert_chars`** — `rope_t *rope_insert_chars(rope_t *rope, size_t char_pos, const char *str, size_t len);`
- **`rope_delete_bytes`** — `rope_t *rope_delete_bytes(rope_t *rope, size_t byte_start, size_t byte_len);`
- **`rope_delete_chars`** — `rope_t *rope_delete_chars(rope_t *rope, size_t char_start, size_t char_len);`
- **`rope_concat`** — `rope_t *rope_concat(rope_t *left, rope_t *right);`
- **`rope_split_bytes`** — `rope_t *rope_split_bytes(rope_t *rope, size_t byte_pos, rope_t **right_out);`
- **`rope_split_chars`** — `rope_t *rope_split_chars(rope_t *rope, size_t char_pos, rope_t **right_out);`
- **`rope_substring_bytes`** — `rope_t *rope_substring_bytes(const rope_t *rope, size_t start, size_t len);`
- **`rope_substring_chars`** — `rope_t *rope_substring_chars(const rope_t *rope, size_t start, size_t len);`
- **`rope_to_string`** — `char *rope_to_string(const rope_t *rope, size_t *len_out);`
- **`rope_validate_utf8`** — `bool rope_validate_utf8(const rope_t *rope);`
- **`rope_iter_init`** — `void rope_iter_init(rope_iter_t *iter, const rope_t *rope, size_t char_pos);`
- **`rope_iter_next_char`** — `bool rope_iter_next_char(rope_iter_t *iter, uint32_t *codepoint);`
- **`rope_iter_prev_char`** — `bool rope_iter_prev_char(rope_iter_t *iter, uint32_t *codepoint);`
- **`rope_iter_seek_char`** — `void rope_iter_seek_char(rope_iter_t *iter, size_t char_pos);`
- **`rope_iter_seek_byte`** — `void rope_iter_seek_byte(rope_iter_t *iter, size_t byte_pos);`
- **`rope_iter_destroy`** — `void rope_iter_destroy(rope_iter_t *iter);`
- **`rope_chunk_at_char`** — `bool rope_chunk_at_char(const rope_t *rope, size_t char_pos, chunk_info_t *info);`
- **`rope_prev_chunk`** — `bool rope_prev_chunk(const rope_t *rope, chunk_info_t *current, chunk_info_t *prev);`
- **`rope_chunk_data`** — `const char *rope_chunk_data(const chunk_info_t *info);`
- **`rope_chunk_byte_len`** — `size_t rope_chunk_byte_len(const chunk_info_t *info);`
- **`rope_chunk_char_len`** — `size_t rope_chunk_char_len(const chunk_info_t *info);`
- **`rope_line_count`** — `size_t rope_line_count(const rope_t *rope);`
- **`rope_line_to_char`** — `size_t rope_line_to_char(const rope_t *rope, size_t line);`
- **`rope_line_to_byte`** — `size_t rope_line_to_byte(const rope_t *rope, size_t line);`
- **`rope_char_to_line`** — `size_t rope_char_to_line(const rope_t *rope, size_t char_pos);`
- **`rope_byte_to_line`** — `size_t rope_byte_to_line(const rope_t *rope, size_t byte_pos);`
- **`utf8_char_len`** — `size_t utf8_char_len(uint8_t first_byte);`
- **`rope_each_newline`** — `void rope_each_newline(const rope_t *rope, void (*callback)(size_t char_pos, void *userdata), void *userdata);`
- **`dstack_new`** — `static inline dstack_t dstack_new(void) { dstack_t s;`
- **`dstack_free`** — `} static inline void dstack_free(dstack_t *s) { free(s->data);`
- **`dstack_pop`** — `} static inline void *dstack_pop(dstack_t *s) { return s->data[--s->sp];`
- **`node_alloc`** — `static inline rope_node_t *node_alloc(void) { rope_node_t *n;`
- **`memset`** — `memset(n, 0, sizeof *n);`
- **`free`** — `else free(n);`
- **`return`** — `case 2: return ((first & 0x1F) << 6) | ((uint8_t)str[1] & 0x3F);`
- **`return`** — `case 3: return ((first & 0x0F) << 12) | (((uint8_t)str[1] & 0x3F) << 6) | ((uint8_t)str[2] & 0x3F);`
- **`return`** — `case 4: return ((first & 0x07) << 18) | (((uint8_t)str[1] & 0x3F) << 12) | (((uint8_t)str[2] & 0x3F) << 6) | ((uint8_t)str[3] & 0x3F);`
- **`node_byte_len`** — `} static size_t node_byte_len(const rope_node_t *n);`
- **`node_char_len`** — `static size_t node_char_len(const rope_node_t *n);`
- **`node_newline_count`** — `static size_t node_newline_count(const rope_node_t *n);`
- **`node_byte_len`** — `static size_t node_byte_len(const rope_node_t *n) { if (!n) return 0;`
- **`node_byte_len`** — `return n->byte_weight + node_byte_len(n->branch.right);`
- **`node_char_len`** — `} static size_t node_char_len(const rope_node_t *n) { if (!n) return 0;`
- **`node_char_len`** — `return n->char_weight + node_char_len(n->branch.right);`
- **`node_newline_count`** — `} static size_t node_newline_count(const rope_node_t *n) { if (!n) return 0;`
- **`node_newline_count`** — `return n->newline_weight + node_newline_count(n->branch.right);`
- **`node_update_weights`** — `} static void node_update_weights(rope_node_t *n) { if (!n || n->is_leaf) return;`
- **`memcpy`** — `memcpy(n->leaf.data, str, byte_len);`
- **`node_deep_free`** — `} static void node_deep_free(rope_node_t *n) { if (!n) return;`
- **`node_deep_free`** — `} else { node_deep_free(n->branch.left);`
- **`node_deep_free`** — `node_deep_free(n->branch.right);`
- **`node_free`** — `} node_free(n);`
- **`node_color`** — `} static inline rb_color_t node_color(const rope_node_t *n) { return n ? n->color : RB_BLACK;`
- **`rotate_left`** — `} static rope_node_t *rotate_left(rope_node_t *n) { if (!n || !n->branch.right || n->is_leaf || n->branch.right->is_leaf) return n;`
- **`node_update_weights`** — `node_update_weights(n);`
- **`node_update_weights`** — `node_update_weights(r);`
- **`rotate_right`** — `} static rope_node_t *rotate_right(rope_node_t *n) { if (!n || !n->branch.left || n->is_leaf || n->branch.left->is_leaf) return n;`
- **`node_update_weights`** — `node_update_weights(l);`
- **`node_set_color`** — `node_set_color(n->branch.left, RB_BLACK);`
- **`node_set_color`** — `node_set_color(n->branch.right, RB_BLACK);`
- **`balance`** — `} static rope_node_t *balance(rope_node_t *n) { if (!n || n->is_leaf) return n;`
- **`rope_new`** — `} rope_t *rope_new(void) { return calloc(1, sizeof(rope_t));`
- **`rope_free`** — `} void rope_free(rope_t *r) { if (!r) return;`
- **`node_deep_free`** — `node_deep_free(r->root);`
- **`free`** — `free(r);`
- **`rope_byte_length`** — `} size_t rope_byte_length(const rope_t *r) { return r ? r->byte_len : 0;`
- **`rope_char_length`** — `} size_t rope_char_length(const rope_t *r) { return r ? r->char_len : 0;`
- **`utf8_decode`** — `return utf8_decode(n->leaf.data + byte_pos, n->leaf.byte_len - byte_pos, &br);`
- **`memcpy`** — `memcpy(buf + copied, n->leaf.data + target, to_copy);`
- **`dstack_free`** — `} } } } dstack_free(&stk);`
- **`rope_copy_bytes`** — `return rope_copy_bytes(r, byte_start, byte_end - byte_start, buf, bufsize);`
- **`rope_free`** — `rope_free(left);`
- **`rope_free`** — `rope_free(right);`
- **`free`** — `free(leaf->leaf.data);`
- **`node_free`** — `node_free(leaf);`
- **`node_split_recursive`** — `node_split_recursive(n->branch.left, byte_pos, &ll, &lr);`
- **`node_split_recursive`** — `node_split_recursive(n->branch.right, byte_pos - n->byte_weight, &rl, &rr);`
- **`rope_new`** — `return rope_new();`
- **`node_split_recursive`** — `node_split_recursive(r->root, byte_pos, &lt, &rt);`
- **`node_byte_len`** — `(*right_out)->byte_len = node_byte_len(rt);`
- **`node_char_len`** — `(*right_out)->char_len = node_char_len(rt);`
- **`node_newline_count`** — `(*right_out)->newlines = node_newline_count(rt);`
- **`rope_free`** — `rope_free(r);`
- **`rope_split_bytes`** — `return rope_split_bytes(r, byte_pos, right_out);`
- **`node_insert_bytes`** — `} static rope_node_t *node_insert_bytes(rope_node_t *n, size_t byte_pos, const char *str, size_t len);`
- **`rope_insert_bytes`** — `rope_t *rope_insert_bytes(rope_t *r, size_t byte_pos, const char *str, size_t len) { if (!r || !len) return r;`
- **`free`** — `free(n->leaf.data);`
- **`node_free`** — `node_free(n);`
- **`balance`** — `return balance(node_new_branch(balance(node_new_branch(left, mid)), right));`
- **`balance`** — `return balance(n);`
- **`rope_insert_chars`** — `} rope_t *rope_insert_chars(rope_t *r, size_t char_pos, const char *str, size_t len) { if (!r) return NULL;`
- **`rope_insert_bytes`** — `return rope_insert_bytes(r, byte_pos, str, len);`
- **`rope_delete_bytes`** — `return rope_delete_bytes(r, byte_start, byte_end - byte_start);`
- **`free`** — `free(buf);`
- **`rope_substring_bytes`** — `return rope_substring_bytes(r, byte_start, byte_end - byte_start);`
- **`dstack_free`** — `} dstack_free(&stk);`
- **`rope_validate_utf8`** — `} bool rope_validate_utf8(const rope_t *r) { if (!r) return true;`
- **`free`** — `free(s);`
- **`rope_chunk_data`** — `} const char *rope_chunk_data(const chunk_info_t *info) { if (!info || !info->leaf) return NULL;`
- **`rope_chunk_byte_len`** — `} size_t rope_chunk_byte_len(const chunk_info_t *info) { if (!info || !info->leaf) return 0;`
- **`rope_chunk_char_len`** — `} size_t rope_chunk_char_len(const chunk_info_t *info) { if (!info || !info->leaf) return 0;`
- **`rope_chunk_at_char`** — `} bool rope_chunk_at_char(const rope_t *r, size_t char_pos, chunk_info_t *info) { if (!r || !r->root || !info) return false;`
- **`rope_prev_chunk`** — `} bool rope_prev_chunk(const rope_t *r, chunk_info_t *current, chunk_info_t *prev) { if (!r || !current || !prev) return false;`
- **`rope_chunk_at_char`** — `return rope_chunk_at_char(r, current->leaf_start_char - 1, prev);`
- **`dstack_push`** — `dstack_push(stk, (void *)(uintptr_t)right_start);`
- **`dstack_push`** — `dstack_push(stk, n);`
- **`dstack_clear`** — `dstack_clear(&state->stk);`
- **`dstack_push`** — `dstack_push(&state->stk, (void *)(uintptr_t)right_start);`
- **`dstack_push`** — `dstack_push(&state->stk, n);`
- **`rope_iter_init`** — `} } void rope_iter_init(rope_iter_t *iter, const rope_t *rope, size_t char_pos) { if (!iter) return;`
- **`iter_seek_internal`** — `iter_seek_internal(iter, rope, char_pos);`
- **`rope_iter_seek_char`** — `} rope_iter_seek_char(iter, iter->char_pos - 1);`
- **`rope_iter_seek_char`** — `} void rope_iter_seek_char(rope_iter_t *iter, size_t char_pos) { if (!iter || !iter->rope) return;`
- **`iter_seek_internal`** — `else iter_seek_internal(iter, iter->rope, char_pos);`
- **`rope_iter_seek_byte`** — `} void rope_iter_seek_byte(rope_iter_t *iter, size_t byte_pos) { if (!iter || !iter->rope) return;`
- **`rope_iter_seek_char`** — `rope_iter_seek_char(iter, char_pos);`
- **`rope_iter_destroy`** — `} void rope_iter_destroy(rope_iter_t *iter) { if (!iter || !iter->internal) return;`
- **`dstack_free`** — `dstack_free(&state->stk);`
- **`free`** — `free(state);`
- **`rope_line_count`** — `} size_t rope_line_count(const rope_t *r) { return r ? r->newlines + 1 : 1;`
- **`rope_locate_char`** — `static void rope_locate_char(const rope_t *r, size_t char_pos, rope_pos_t *out) { memset(out, 0, sizeof *out);`
- **`rope_char_to_line`** — `} size_t rope_char_to_line(const rope_t *r, size_t char_pos) { if (!r) return 0;`
- **`rope_locate_char`** — `rope_locate_char(r, char_pos, &pos);`
- **`newlines_before_byte`** — `return pos.newlines_before + newlines_before_byte(pos.leaf->leaf.data, pos.byte_off_in_leaf);`
- **`rope_byte_to_line`** — `} size_t rope_byte_to_line(const rope_t *r, size_t byte_pos) { if (!r) return 0;`
- **`newlines_before_byte`** — `return nl + newlines_before_byte(n->leaf.data, byte_pos);`
- **`rope_line_to_char`** — `} size_t rope_line_to_char(const rope_t *r, size_t line) { if (!r) return 0;`
- **`rope_line_to_byte`** — `} size_t rope_line_to_byte(const rope_t *r, size_t line) { if (!r) return 0;`
- **`rope_char_to_byte`** — `return rope_char_to_byte(r, rope_line_to_char(r, line));`
- **`rope_each_newline`** — `} void rope_each_newline(const rope_t *r, void (*callback)(size_t char_pos, void *userdata), void *userdata) { if (!r || !r->root) return;`

### `textprop.h`

- **`textprop_store_init`** — `void textprop_store_init(TextPropStore *s);`
- **`textprop_store_free`** — `void textprop_store_free(TextPropStore *s);`
- **`textprop_store_clear`** — `void textprop_store_clear(TextPropStore *s);`
- **`textprop_set_viewport`** — `void textprop_set_viewport(Buffer *buf, size_t vis_start, size_t vis_end);`
- **`textprop_adjust_insert`** — `void textprop_adjust_insert(Buffer *buf, size_t pos, size_t count);`
- **`textprop_adjust_delete`** — `void textprop_adjust_delete(Buffer *buf, size_t pos, size_t end);`
- **`textprop_get_face`** — `int textprop_get_face(Buffer *buf, size_t pos);`
- **`textprop_get_face_and_next_change`** — `int textprop_get_face_and_next_change(Buffer *buf, size_t pos, size_t limit, size_t *next_change);`
- **`textprop_get`** — `Lisp textprop_get(Buffer *buf, size_t pos, Lisp prop);`
- **`textprop_next_change`** — `size_t textprop_next_change(Buffer *buf, size_t pos);`
- **`textprop_prev_change`** — `size_t textprop_prev_change(Buffer *buf, size_t pos);`
- **`textprop_next_single_change`** — `size_t textprop_next_single_change(Buffer *buf, size_t pos, Lisp prop);`
- **`textprop_prev_single_change`** — `size_t textprop_prev_single_change(Buffer *buf, size_t pos, Lisp prop);`
- **`textprop_is_readonly`** — `bool textprop_is_readonly(Buffer *buf, size_t start, size_t end);`
- **`textprop_snapshot_init`** — `void textprop_snapshot_init(TextPropSnapshot *snapshot);`
- **`textprop_snapshot_range`** — `bool textprop_snapshot_range(Buffer *buf, size_t start, size_t end, TextPropSnapshot *snapshot);`
- **`textprop_snapshot_restore`** — `void textprop_snapshot_restore(Buffer *buf, size_t start, const TextPropSnapshot *snapshot);`
- **`textprop_snapshot_append`** — `bool textprop_snapshot_append(TextPropSnapshot *dst, const TextPropSnapshot *tail);`
- **`textprop_snapshot_free`** — `void textprop_snapshot_free(TextPropSnapshot *snapshot);`
- **`textprop_put`** — `void textprop_put(Buffer *buf, size_t start, size_t end, Lisp prop, Lisp value);`
- **`textprop_add_face`** — `void textprop_add_face(Buffer *buf, size_t start, size_t end, Lisp face);`
- **`textprop_remove_face`** — `void textprop_remove_face(Buffer *buf, size_t start, size_t end, Lisp face);`
- **`textprop_put_fast`** — `void textprop_put_fast(Buffer *buf, size_t start, size_t end, Lisp prop, Lisp value);`
- **`textprop_replace_range`** — `void textprop_replace_range(Buffer *buf, size_t start, size_t end, const TextPropSpan *new_spans, size_t n);`
- **`textprop_copy_range`** — `bool textprop_copy_range(Buffer *buf, size_t start, size_t end, TextPropSpan **out_spans, size_t *out_count);`
- **`textprop_clone_spans`** — `bool textprop_clone_spans(const TextPropSpan *spans, size_t count, TextPropSpan **out_spans);`
- **`textprop_free_spans`** — `void textprop_free_spans(TextPropSpan *spans, size_t count);`
- **`textprop_apply_spans`** — `void textprop_apply_spans(Buffer *buf, size_t destination, const TextPropSpan *spans, size_t count);`
- **`textprop_remove`** — `void textprop_remove(Buffer *buf, size_t start, size_t end);`
- **`textprop_remove_property`** — `void textprop_remove_property(Buffer *buf, size_t start, size_t end, Lisp prop);`
- **`notify_text_modified`** — `static inline void notify_text_modified(Buffer *buf) { (void)buf;`
- **`put_text_property`** — `} void put_text_property(Buffer *buf, size_t start, size_t end, Lisp prop, Lisp value);`
- **`put_text_property_fast`** — `void put_text_property_fast(Buffer *buf, size_t start, size_t end, Lisp prop, Lisp value);`
- **`get_text_property`** — `Lisp get_text_property(Buffer *buf, size_t pos, Lisp prop);`
- **`get_text_property_face`** — `int get_text_property_face(Buffer *buf, size_t pos);`
- **`get_face_id_and_next_change`** — `int get_face_id_and_next_change(Buffer *buf, size_t pos, size_t limit, size_t *next_change);`
- **`get_text_property_field`** — `Lisp get_text_property_field(Buffer *buf, size_t pos);`
- **`next_property_change`** — `size_t next_property_change(Buffer *buf, size_t pos);`
- **`previous_property_change`** — `size_t previous_property_change(Buffer *buf, size_t pos);`
- **`next_single_property_change`** — `size_t next_single_property_change(Buffer *buf, size_t pos, Lisp prop);`
- **`previous_single_property_change`** — `size_t previous_single_property_change(Buffer *buf, size_t pos, Lisp prop);`
- **`remove_text_properties`** — `void remove_text_properties(Buffer *buf, size_t start, size_t end);`
- **`remove_text_property`** — `void remove_text_property(Buffer *buf, size_t start, size_t end, Lisp prop);`
- **`clear_text_properties`** — `void clear_text_properties(Buffer *buf);`
- **`is_range_readonly`** — `bool is_range_readonly(Buffer *buf, size_t start, size_t end);`
- **`prop_get`** — `Lisp prop_get(PropValue *pv, Lisp key);`
- **`init_textprop_bindings`** — `void init_textprop_bindings(void);`

### `theme.h`

- **`init_themes`** — `void init_themes(void);`
- **`free_themes`** — `void free_themes(void);`
- **`get_theme`** — `Theme *get_theme(const char *name);`
- **`register_theme`** — `void register_theme(const char *name, const char *description);`
- **`load_theme`** — `bool load_theme(const char *name);`
- **`enable_theme`** — `void enable_theme(const char *name);`
- **`disable_theme`** — `bool disable_theme(const char *name);`
- **`disable_all_themes`** — `void disable_all_themes(void);`
- **`lisp_load_theme`** — `} Lisp lisp_load_theme(Lisp name);`
- **`lisp_disable_theme`** — `Lisp lisp_disable_theme(Lisp name);`
- **`lisp_custom_theme_set_faces_values`** — `Lisp lisp_custom_theme_set_faces_values(size_t argc, const Lisp *argv);`
- **`init_theme_bindings`** — `void init_theme_bindings(void);`

### `trace.h`

- **`trace_init`** — `void trace_init(void);`
- **`trace_report`** — `void trace_report(void);`
- **`trace_frame_done`** — `void trace_frame_done(void);`
- **`trace_now`** — `static inline uint64_t trace_now(void) { struct timespec ts;`
- **`clock_gettime`** — `clock_gettime(CLOCK_MONOTONIC, &ts);`
- **`return`** — `return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;`
- **`trace_scope_exit`** — `} void trace_scope_exit(TraceScope *ts);`
- **`trace_push`** — `bool trace_push(TraceSlot slot);`

### `treesit.h`

- **`init_treesit`** — `void init_treesit(void);`
- **`cleanup_treesit`** — `void cleanup_treesit(void);`
- **`treesit_load_language`** — `const TSLanguage *treesit_load_language(const char *lang_name);`
- **`treesit_language_available_p`** — `bool treesit_language_available_p(const char *lang_name);`
- **`treesit_parser_create`** — `TreeSitterState *treesit_parser_create(const char *lang_name);`
- **`treesit_parser_delete`** — `void treesit_parser_delete(TreeSitterState *state);`
- **`treesit_parser_set_language`** — `void treesit_parser_set_language(TreeSitterState *state, const char *lang_name);`
- **`treesit_parse_buffer`** — `bool treesit_parse_buffer(Buffer *buf);`
- **`treesit_update_tree`** — `void treesit_update_tree(Buffer *buf, size_t start_byte, size_t old_end_byte, size_t new_end_byte, TSPoint start_point, TSPoint old_end_point, TSPoint new_end_point);`
- **`treesit_reparse_if_needed`** — `void treesit_reparse_if_needed(Buffer *buf);`
- **`treesit_char_to_point`** — `TSPoint treesit_char_to_point(Buffer *buf, size_t char_pos);`
- **`treesit_byte_to_char`** — `size_t treesit_byte_to_char(Buffer *buf, size_t byte_offset);`
- **`treesit_char_to_byte`** — `size_t treesit_char_to_byte(Buffer *buf, size_t char_pos);`
- **`treesit_invalidate_point_cache`** — `void treesit_invalidate_point_cache(Buffer *buf);`
- **`treesit_set_highlight_query`** — `bool treesit_set_highlight_query(TreeSitterState *state, const char *query_string);`
- **`treesit_apply_highlights`** — `void treesit_apply_highlights(Buffer *buf);`
- **`treesit_apply_highlights_after_edit`** — `void treesit_apply_highlights_after_edit(Buffer *buf, TSTree *old_tree);`
- **`treesit_apply_highlights_viewport`** — `void treesit_apply_highlights_viewport(Buffer *buf, size_t visible_bytes);`
- **`treesit_apply_highlights_range`** — `void treesit_apply_highlights_range(Buffer *buf, uint32_t start_byte, uint32_t end_byte);`
- **`treesit_root_node`** — `TSNode treesit_root_node(TreeSitterState *state);`
- **`treesit_node_at_char`** — `TSNode treesit_node_at_char(Buffer *buf, size_t char_pos);`
- **`treesit_node_type`** — `char *treesit_node_type(TSNode node);`
- **`treesit_node_named_p`** — `bool treesit_node_named_p(TSNode node);`
- **`treesit_node_start_byte`** — `size_t treesit_node_start_byte(TSNode node);`
- **`treesit_node_end_byte`** — `size_t treesit_node_end_byte(TSNode node);`
- **`treesit_debug_print_tree`** — `void treesit_debug_print_tree(Buffer *buf);`
- **`init_treesit_bindings`** — `void init_treesit_bindings(void);`

### `undo.h`

- **`undo_init`** — `void undo_init(Buffer *buf);`
- **`undo_cleanup`** — `void undo_cleanup(UndoState *state);`
- **`undo_reset_hotpath_profile`** — `void undo_reset_hotpath_profile(void);`
- **`undo_record_pool_allocations`** — `uint64_t undo_record_pool_allocations(void);`
- **`undo_record_insert`** — `void undo_record_insert(Buffer *buf, size_t beg, size_t end);`
- **`undo_record_delete`** — `void undo_record_delete(Buffer *buf, const char *text, size_t len, ssize_t position);`
- **`undo_record_position`** — `void undo_record_position(Buffer *buf, size_t position);`
- **`undo_record_modtime`** — `void undo_record_modtime(Buffer *buf, time_t timestamp);`
- **`undo_record_property`** — `void undo_record_property(Buffer *buf, Lisp prop, Lisp value, size_t beg, size_t end);`
- **`undo_record_apply`** — `void undo_record_apply(Buffer *buf, Lisp fun_name, Lisp args);`
- **`undo_record_apply_selective`** — `void undo_record_apply_selective(Buffer *buf, ssize_t delta, size_t beg, size_t end, Lisp fun_name, Lisp args);`
- **`undo_record_marker`** — `void undo_record_marker(Buffer *buf, Lisp marker, ssize_t distance);`
- **`undo_boundary`** — `void undo_boundary(Buffer *buf);`
- **`undo_boundary_if_needed`** — `void undo_boundary_if_needed(Buffer *buf);`
- **`primitive_undo`** — `Lisp primitive_undo(int count, Lisp list, Buffer *buf);`
- **`undo_command`** — `void undo_command(int arg);`
- **`undo_only_command`** — `void undo_only_command(int arg);`
- **`undo_truncate`** — `void undo_truncate(Buffer *buf);`
- **`undo_amalgamate`** — `void undo_amalgamate(Buffer *buf);`
- **`undo_list_to_lisp`** — `Lisp undo_list_to_lisp(Buffer *buf);`
- **`undo_list_from_lisp`** — `void undo_list_from_lisp(Buffer *buf, Lisp list);`
- **`undo_list_empty`** — `bool undo_list_empty(Buffer *buf);`
- **`undo_in_region`** — `bool undo_in_region(Buffer *buf);`
- **`buffer_undo_list_lisp`** — `Lisp buffer_undo_list_lisp(Buffer *buf);`
- **`undo_disable`** — `void undo_disable(Buffer *buf);`
- **`undo_enable`** — `void undo_enable(Buffer *buf);`
- **`undo_enabled`** — `bool undo_enabled(Buffer *buf);`
- **`get_undo_limit`** — `size_t get_undo_limit(void);`
- **`get_undo_strong_limit`** — `size_t get_undo_strong_limit(void);`
- **`get_undo_outer_limit`** — `size_t get_undo_outer_limit(void);`
- **`get_undo_ask_before_discard`** — `bool get_undo_ask_before_discard(void);`
- **`init_undo_bindings`** — `void init_undo_bindings(void);`

### `util.h`

- **`read_entire_file`** — `char *read_entire_file(const char *path, size_t *out_len);`

### `wm.h`

- **`wm_init`** — `void wm_init(WindowManager *wm, Buffer *initial_buffer, Buffer *minibuffer, float x, float y, float width, float height, float line_height);`
- **`wm_cleanup`** — `void wm_cleanup(WindowManager *wm);`
- **`split_window_below`** — `void split_window_below();`
- **`split_window_right`** — `void split_window_right();`
- **`split_root_window_below`** — `Window* split_root_window_below(int size);`
- **`fit_window_to_buffer`** — `void fit_window_to_buffer(Window *win);`
- **`window_try_horizontal_split`** — `bool window_try_horizontal_split(Window *win);`
- **`window_try_vertical_split`** — `bool window_try_vertical_split(Window *win);`
- **`split_window_sensibly`** — `Window* split_window_sensibly();`
- **`display_buffer`** — `Window* display_buffer(Buffer *buffer);`
- **`delete_window`** — `void delete_window();`
- **`delete_other_windows`** — `void delete_other_windows();`
- **`other_window`** — `void other_window();`
- **`next_window`** — `Window* next_window(Window *current);`
- **`previous_window`** — `Window* previous_window(Window *current);`
- **`is_leaf_window`** — `bool is_leaf_window(Window *win);`
- **`is_minibuffer_window`** — `bool is_minibuffer_window(Window *win);`
- **`count_windows`** — `int count_windows();`
- **`get_selected_window`** — `Window* get_selected_window();`
- **`get_selected_buffer`** — `Buffer* get_selected_buffer();`
- **`calculate_minibuffer_height`** — `float calculate_minibuffer_height();`
- **`wm_recalculate_layout`** — `void wm_recalculate_layout();`
- **`wm_draw`** — `void wm_draw(WindowManager *wm);`
- **`balance_windows`** — `void balance_windows();`
- **`enlarge_window`** — `void enlarge_window();`
- **`shrink_window`** — `void shrink_window();`
- **`window_create`** — `Window* window_create(Window *parent, Buffer *buffer);`
- **`window_destroy`** — `void window_destroy(Window *win);`
- **`collect_leaf_windows`** — `int collect_leaf_windows(Window *win, Window **leaves, int max);`
- **`debug_print_windows`** — `void debug_print_windows();`
- **`update_window_scroll`** — `void update_window_scroll(Window *win);`
- **`update_windows_scroll`** — `void update_windows_scroll();`
- **`update_window_scroll_lerp`** — `void update_window_scroll_lerp(Window *win);`
- **`wm_note_point_change`** — `void wm_note_point_change(Window *win, Buffer *buffer, size_t old_point, size_t new_point);`
- **`wm_reset_scroll_profile`** — `void wm_reset_scroll_profile(void);`
- **`wm_scroll_cache_fast_hits`** — `uint64_t wm_scroll_cache_fast_hits(void);`
- **`wm_scroll_visibility_fast_hits`** — `uint64_t wm_scroll_visibility_fast_hits(void);`
- **`recenter`** — `void recenter();`
- **`recenter_top_bottom`** — `void recenter_top_bottom();`
- **`scroll_up_command`** — `void scroll_up_command();`
- **`scroll_down_command`** — `void scroll_down_command();`
- **`scroll_other_window`** — `void scroll_other_window();`
- **`scroll_other_window_down`** — `void scroll_other_window_down();`
- **`move_to_window_line`** — `void move_to_window_line();`
- **`move_to_window_line_top_bottom`** — `void move_to_window_line_top_bottom();`
- **`save_window_configuration`** — `WindowConfiguration save_window_configuration();`
- **`restore_window_recursive`** — `Window* restore_window_recursive(WindowSnapshot *snapshots, int index, Window *parent);`
- **`restore_window_configuration`** — `void restore_window_configuration(WindowConfiguration *config);`
- **`free_window_configuration`** — `void free_window_configuration(WindowConfiguration *config);`
- **`recalculate_window_geometry`** — `void recalculate_window_geometry(Window *win);`
- **`window_at_pos`** — `Window* window_at_pos(float x, float y);`
- **`point_at_window_pos`** — `size_t point_at_window_pos(Window *win, float click_x, float click_y);`
- **`mouse_set_point`** — `void mouse_set_point(Window *window, int x, int y);`
- **`get_buffer_window`** — `Window* get_buffer_window(Buffer *buffer);`
- **`lisp_window_min_pixel_height`** — `Lisp lisp_window_min_pixel_height(Lisp window_obj);`
- **`lisp_window_min_pixel_width`** — `Lisp lisp_window_min_pixel_width(Lisp window_obj);`
- **`init_wm_bindings`** — `void init_wm_bindings(void);`

### `x11_colors.h`

- **`lookup_x11_color`** — `const X11Color *lookup_x11_color(const char *name);`

## Appendix G. Repository metrics

Counts below describe this documentation snapshot and are intended as scale/orientation
evidence, not vanity metrics. Generated binaries, Git internals, and sibling Monad/Obsidian
repositories are excluded.

| Category                          | Files | Source lines |
|-----------------------------------|-------|--------------|
| Top-level C implementation units  | 30    | 37,987       |
| Top-level headers                 | 29    | 3,916        |
| Shipped Lisp/editor Monad modules | 25    | 3,897        |
| Shipped Monad themes              | 23    | 1,745        |
| Shell test drivers                | 42    | 1,831        |
| Monad test programs               | 78    | 2,114        |
| Markdown design/compat docs       | 2     | 466          |

Git snapshot documented here: `c752f51` — Stabilize frames, minibuffer layout, and face
shaders.

## License

This repository snapshot does not contain a `LICENSE` file. Do not infer redistribution or
contribution terms from this README alone. Before publishing Glemax under a specific
open-source license, add the chosen license text and update this section with the exact
identifier and contribution expectations.

## Closing perspective

Glemax has crossed an important architectural boundary. The project no longer needs Guile to
pretend that its extension environment is independent: the production editor actually runs
on its own Monad compiler/runtime/object-space stack. The Lisp-shaped library has moved with
it, the editor can retain live Monad closures as commands, and the test suite actively
rejects regression back to the old runtime.

That does not finish the project. It makes the next phase possible. With one runtime, one
persistent language image, explicit C ↔ Monad ownership, real editor objects, a tested
native command ABI, and a syntax-transformer system already expressing Lisp-style forms,
Glemax can now treat deeper Emacs compatibility as a compiler/editor semantics problem
instead of an embedding compromise.

The long-term challenge is therefore sharper and more interesting: keep expanding the
observable Emacs contract, keep the architecture honest, keep hot paths measurable, and keep
moving high-level editor policy into the language that Glemax itself is proving can host it.


**Glemax is an editor, a language-embedding test bed, and a statement that the programmable
editor model can be rebuilt without carrying its historical runtime forever.**
