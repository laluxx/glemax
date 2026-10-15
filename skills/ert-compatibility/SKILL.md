# ERT compatibility skill

Use this skill as the single entry point for work on `tests/ert/`, the
Monad-hosted ERT implementation, and Elisp compatibility that blocks those
tests. Read it before changing any ERT API, fixture, runner, or ERT metadata.

## Goal and boundaries

The target is behavioral compatibility with GNU Emacs ERT, not a look-alike
test framework. Port upstream contracts from the local Emacs checkout at
`~/xos/emacs/lisp/emacs-lisp/ert.el` and
`~/xos/emacs/test/lisp/emacs-lisp/ert-tests.el`. Prefer those sources over
memory. The installed ERT reference may be under
`/usr/local/share/emacs/<version>/lisp/emacs-lisp/ert.el.gz`.

ERT tests stay as `.el` and execute as Elisp in the Monad-hosted Glemax image.
Do not translate fixtures into Monad syntax. Monad-native editor and language
tests remain in their existing lanes. Use a separate ERT fixture only for an
independent externally observable behavior.

## Canonical map

| Concern                                 | Canonical location                                                   |
|-----------------------------------------|----------------------------------------------------------------------|
| ERT public behavior and implementation  | `lisp/ert.mon`                                                       |
| Elisp source-level compatibility macros | `lisp/subr.mon`                                                      |
| Elisp ERT fixtures                      | `tests/ert/{core,reader,elisp}/`                                     |
| Test category graph                     | `tests/ert/categories.toml`                                          |
| Monad-hosted ERT UI and selection       | `tests/ert/run.py`, `run.sh`                                         |
| GNU Emacs reference execution           | `tests/ert/run-native.sh`                                            |
| Test contracts and known gaps           | `tests/ert/README.md`, `tests/README.md`                             |
| Compiler metadata conventions           | `../monadc/context/test-contracts.org`, `../monadc/tests/README.org` |

`tests/README.md` is the suite-level index. This skill is the working
procedure; do not create parallel ERT guidance elsewhere.

## Required workflow

1. Identify the relevant Emacs implementation and exact upstream self-test.
   Record the test name and file in `TEST-CONTEXT` or a leading fixture note.
2. Read the equivalent Monad implementation and runner contract before
   editing. Keep the existing test-object representation and runner protocol
   unless upstream semantics require a change.
3. Add or extend an atomic Elisp fixture. Keep top-level metadata bare and
   before executable forms; never wrap metadata in `()` or turn it into a
   comment.
4. Run the same Elisp case under Monad and native Emacs. Differences are
   compatibility findings, not reasons to rewrite the fixture.
5. Update the known-gap list when a contract is still unsupported. Never
   describe a partial subset as full compatibility.

## ERT fixture metadata

Each `.el` fixture begins with the lexical-binding cookie followed by bare
top-level `:TEST-KEY value` metadata:

- `TEST-ID`: stable, unique fixture identity.
- `TEST-CONTEXT`: upstream contract or local subsystem.
- `TEST-PURPOSE`: reason for the fixture.
- `TEST-ATOM`: one behavior atom.
- `TEST-EXPECT`: observable pass condition.
- `TEST-TIER`: regression or compatibility.
- `TEST-CATEGORY`: registered category from `categories.toml`.

Categories form a rooted parent graph. A fixture links to exactly one category;
categories can have nested descendants. The fixture's `TEST-CONTEXT` is its
upstream-contract edge. `--category ID` selects fixtures in that category and
all descendants. Do not invent a category for a one-off label; extend an
existing category only when the behavior has the same responsibility.

One behavior per fixture; organize atomically inside `core/` (ERT APIs),
`reader/` (reader behavior), or `elisp/` (general Elisp macro behavior).
Adapted upstream tests cite their original ERT test.

## Commands and acceptance

```sh
tests/ert/run.sh                                      # Monad ERT lane
tests/ert/run.sh --name ert-core-select-exact-test    # one exact test
tests/ert/run.sh tests/ert/core/select-exact.el ert-core-select-exact-test
tests/ert/run.sh --category ert.core                  # category subtree
tests/ert/run.sh --list --category ert.reader         # inspect fixture links
tests/ert/run.sh --validate-metadata                  # metadata/category graph
tests/ert/run-native.sh                               # GNU Emacs reference lane
tests/ert/run-native.sh ert-core-select-exact-test    # one native test
```

For behavior changes, run the specific Monad test and matching native Emacs
test, then the complete Monad and native ERT lanes when feasible. Also run
metadata validation after changing fixtures or category declarations. A
successful Emacs run proves only that the fixture is valid Emacs Lisp; it does
not prove Monad compatibility.

## Compatibility priorities

Port ERT semantics as upstream exposes them: registration, test objects and
accessors, result types and expectations, selectors and test universes,
assertion/error conditions, skip behavior, batch reporting, and interactive
results. Preserve exact distinctions among pass, expected failure, unexpected
pass, and unexpected failure. Prefer macro expansion in Elisp syntax when
possible; add compiler/runtime support only when the AST cannot represent the
required behavior.

Before claiming coverage, check whether the upstream contract requires
lexical mutation, condition inheritance, function predicates, skip results,
dynamic bindings, or interactive result objects. If unsupported, keep the
limitation explicit and add a failing compatibility fixture when the feature
is safely executable.
