# ERT compatibility lane

ERT-origin test bodies stay as Elisp in `core/` and `reader/`; `elisp/` covers
Elisp macro compatibility. The Monad runner loads the files through the
embedded syntax/macros and registers their `ert-deftest` forms. The same bodies
also run under GNU Emacs ERT.

Each fixture starts with bare `:TEST-KEY value` metadata lines after the
lexical-binding cookie. These are top-level Monad metadata, not comments or
parenthesized forms; the native reference runner strips them before Emacs loads
the otherwise unchanged Elisp fixture.

- `TEST-ID`: stable unique fixture ID.
- `TEST-CONTEXT`: upstream behavior or subsystem.
- `TEST-PURPOSE`: behavior under test.
- `TEST-ATOM`: smallest independently understood behavior group.
- `TEST-EXPECT`: observable pass condition.
- `TEST-TIER`: regression or compatibility tier.
- `TEST-CATEGORY`: registered ERT category from `categories.toml`.

Keep one behavior atom per file, with one test per fixture. Adaptations cite
the originating Emacs `test/lisp/emacs-lisp/ert-tests.el` test in a leading
`core/` covers ERT API behavior; `reader/` covers reader syntax;
`elisp/` exercises ordinary Elisp syntax macros in `.el` fixtures. New
categories should be directories, not filename prefixes in a flat folder.
The metadata category graph is registered in `categories.toml`: each fixture
links to one category, categories link to their parent, and the upstream
contract is linked through `TEST-CONTEXT`. `--category ID` selects the category
and descendants; metadata validation rejects missing categories, unknown
category links, duplicate IDs, and parent cycles.

The Monad layer currently implements `ert-deftest` documentation,
`:expected-result` (including `and`/`or`/`not` result-type composition and
expected-failure batch classification), and `:tags`; selector forms `nil`,
`t`, exact symbols, regexps, `member`, `eql`, test objects, `tag`, `and`, `or`,
and `not`; and the core assertion and result APIs. The supported subset is
checked against upstream ERT cases. Predicate and result-state selectors and
the structured interactive result UI remain separate compatibility gaps.

Run the lane, validate its metadata, or select exactly one test:

```sh
tests/ert/run.sh
tests/ert/run.sh --validate-metadata
tests/ert/run.sh --category ert.core
tests/ert/run.sh --list --category ert.reader
tests/ert/run.sh tests/ert/core/select-exact.el ert-core-select-exact-test
```

[`../../skills/ert-compatibility/SKILL.md`](../../skills/ert-compatibility/SKILL.md)
is the canonical work procedure and compatibility map for this lane.
The runner starts an isolated Glemax image per selected case. Run
`tests/ert/run-native.sh` to execute the Elisp bodies with GNU Emacs as the
reference implementation; pass an exact test name to select one case. A
passing native run does not imply that an API is implemented by Monad; current
compatibility limits are listed in `../README.md`.
