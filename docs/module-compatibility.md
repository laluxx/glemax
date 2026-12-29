# Migrated module audit

This is the behavior inventory for the restoration task in
[`etc/TODO.org`](../etc/TODO.org). The editor has one persistent Monad image;
the editor C API supplies buffers, windows, keymaps, timers, files, and ports.
There is no Guile evaluator behind a successfully loaded `.mon` file.

`sh tests/all-lisp-modules-monad.sh` checks the exact set of 33 source modules,
reloads them through that image, and runs
[`module-library-behaviors.mon`](../tests/fixtures/module-library-behaviors.mon).
The fixture checks 17 representative library/mode contracts. A load marker
proves parsing, expansion, and top-level initialization completed; it does not
prove that every procedure in the file works. The command fails if a checked
behavior fails, even when all 24 load markers were printed. `GLEMAX_BIN` can
select another editor binary for this gate and the minor-mode registry gate.

The public batch path preloads the compatibility library, then `timer.mon`,
`minor-mode.mon`, `derived.mon`, and `prog-mode.mon` before loading the remaining
libraries and language modes. Thus reloading all modules atop a normal batch
image is a public integration test, not an isolated dependency-closure test.
Modules do not declare all imports in their source: dependencies below are
read from the definitions and initialization calls. All rows additionally
depend on the shared host API and `subr.mon` Scheme-shaped forms.

| Module                      | Additional dependencies                                                      | Observable coverage                                                                                                                                                                   | Remaining behavior gap                                                                                                                                |
|-----------------------------|------------------------------------------------------------------------------|---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|-------------------------------------------------------------------------------------------------------------------------------------------------------|
| `subr.mon`                  | native Syntax/lambda and list APIs                                            | `tests/lisp-macro-compat.mon`: `progn` sequencing, `defun` argument/body behavior, and documented/undocumented `defvar`; library fixture also checks evaluated `setq` RHS and 0-based region bounds | `defun` accepts untyped identifier parameters only; `defvar` currently re-evaluates an initializer when reloaded, unlike Emacs; all helper combinations and list accessors are not exhaustive |
| `derived.mon`               | native Syntax; buffer-local symbol cells                                     | Library fixture: user-defined macro expansion, interactive command registration, major-mode/name, and body execution; `tests/describe-mode.mon` checks mode values remain buffer-local | Parent hooks and nested inheritance                                                                                                                   |
| `progmodes/prog-mode.mon`   | `derived.mon`                                                                | Library fixture: `prog-mode` major-mode/name                                                                                                                                          | Special-mode read-only transitions and inheritance hooks                                                                                              |
| `minor-mode.mon`            | buffer-local state, keymaps, hook APIs                                       | Library fixture: symbol names, registration/enumeration, migrated registrations, lighter metadata                                                                                     | General minor-mode declarations, enable/disable hooks, global/local isolation, and argument semantics                                                 |
| `minibuffer.mon`            | `derived.mon`; native minibuffer/history/completion                          | Library fixture: mode initialization; `tests/minibuffer-map-monad.sh`, `tests/mx-completion.sh`, and `tests/file-completion.sh` cover native prompt/completion flows                  | GUI navigation with rendered columns, history limits, theme reader, and `with-minibuffer-completions-window`                                          |
| `dired.mon`                 | `derived.mon`; process/file I/O, text properties and renderer invisibility    | `tests/files-isearch-dired.sh`: real listings, buffer-local directory state, `(` full-text-preserving hide/show, and file navigation; reserves Emacs-compatible mark column         | Mark/unmark, deletion, copy, rename, chmod, compression, shell commands, sort, symlinks, spaces, and revert require isolated fixtures                 |
| `diredfl.mon`               | `dired.mon`, `minor-mode.mon`; text properties, face layering, buffer-local/global mode state | `tests/diredfl.sh`: 25 faces, mode registry state, file suffix/compression/ignore rules, date/numeric/permission fields, symlinks, `-F` tags, marks/deletion flags, reversible local/global mode | Autofile face definitions are available but no autofile bookmark provider exists in Glemax; fontification is applied to the live Dired listing directly |
| `ewm.mon`                   | `dired.mon`, `minor-mode.mon`; window configurations                         | `tests/ewm.mon`: splitting, resizing, swapping, monocle mode, workspaces and key priority |
| `nerd-icons.mon`            | `dired.mon`, `minor-mode.mon`; `display` strings in the renderer             | `tests/dired-icons.mon`: icons and faces by name, extension and directory; omitted files; refresh and mode-off cleanup |
| `marginalia.mon`            | `timer.mon`, `simple.mon`; file attributes                                   | `tests/file-completion.mon`, `tests/marginalia-annotation.mon`: annotated file rows |
| `face-remap.mon`            | Native face attributes and renderer face remapping; buffer-local variables; `minor-mode.mon` | `tests/face-remap.mon`: relative/base symbol and plist remaps, relative priority, duplicate/stale cookies, explicit nil base, buffer-face modes, and global height adjustment | Aggregate faces, interactive face-name reading, per-frame attributes, font/fontset specs, indirect-buffer cloning, pinch events, display-derived bounds, variable watchers, and frame resizing |
| `hl-todo.mon`               | native Tree-sitter comment ranges/matches, text properties, edit hooks             | `tests/hl-todo-treesit.mon`: configured TODO/FIXME keywords highlight in comments but not strings; edit refresh and mode-off cleanup | Flymake/rgrep integration and comment insertion outside an existing comment are not implemented |
| `help-fns.mon`              | `help.mon`; minor-mode registry, text buttons, keymaps                       | `tests/describe-mode.mon`, `tests/describe-keymap.mon`: mode docs, active modes, navigable mode buttons, keymap reports                                                         | Outline paging, Info links, and all Emacs help-fns integrations                                                                                       |
| `live-markers.mon`          | native marker and minibuffer completion APIs                                | Module load is checked by the module inventory gate                                                                                                                           | Set/jump/delete/list behavior, marker adjustment at edits, and buffer isolation need dedicated behavior tests                                          |
| `files.mon`                 | `prog-mode.mon` and all selected language modes; regex/mode lookup           | Library fixture: visiting a real `.c` file selects `c-mode`; `tests/files-isearch-dired.sh` and `tests/file-completion.sh` cover native file prompts                                  | Every extension, unmatched filename, nested suffix processing, and find-file hooks                                                                    |
| `find-func.mon`             | native Monad and C registration/implementation source metadata, UTF-8-safe source regexp lookup, loaded Monad module/feature source mapping, function/variable indexes, face-name completion, point readers, overriding and active major/minor keymap lookup | `tests/find-library.mon`: configured-path lookup, source/non-source completion policy, post-visit hook, noselect Monad and native C registration/body locations (including separate C translation units and explicit C-source dispatch), unloaded function/variable/face/alias/feature declaration search, bounded cycle-checked `definition-name` chains, feature and loaded-module source resolution including nested loads, escaped symbol names, generic macro-form fallback across comments/newlines, Emacs regexp classes/groups in buffer and file search, character-position checks after multibyte text, global and per-symbol regexp overrides including callable matchers with caller buffer/point restoration, callable face matchers, face source discovery without loading nonmatching buffers, type-separated completion, symbol-at-point navigation, overriding map shadowing and fallthrough to active major/minor/global bindings, mode arguments, and enable/restore of global bindings | General Emacs `load-history`/compiled-source mapping, function-cell alias/advice resolution, macro expansion, matcher factories over macroexpanded forms, full Emacs regexp language and syntax-table-dependent boundaries, syntax-aware symbol reading, and keymap-parent composition                                                                 |
| `frames.mon`                | native frame/window/file commands; `dired.mon`                               | Library fixture: `switch-to-buffer-other-frame` creates/selects frame and buffer; `tests/frame-keybindings-monad.mon` covers binding presence, creation/cycling, and default deletion | Read-only file, display without selection, directory wrappers, and native window rendering                                                            |
| `keymap.mon`                | regex captures and character/string APIs                                     | Library fixture: modifier stripping; valid plain/modifier/special keys and malformed notation                                                                                         | Exhaustive notation, Unicode keys, modifier permutations, and repeated/ambiguous modifiers                                                            |
| `paren.mon`                 | `minor-mode.mon`, `timer.mon`, native delimiter/highlight APIs               | `tests/show-paren.sh`: nested/mismatched/expression pairs, reenable/disable, face resolution and preservation                                                                         | Delay/idle scheduling, offscreen/context policies, comments/strings, and per-buffer disable                                                           |
| `isearch.mon`               | `minor-mode.mon`; text properties, native event state                        | `tests/files-isearch-dired.sh`: C-s reaches migrated state and updates `isearch-string`                                                                                               | Forward/backward matches, wrap/pause, repeat, partial prefix, deletion, abort restoration, and all lazy highlight ranges                              |
| `timer.mon`                 | monotonic clock; native idle activity; identity tables; `subr.mon` accessors | `tests/timer-repeat-deadline.sh`: repeat deadline advance; `tests/which-key-timer.mon`: nested dispatch and callback cancellation do not duplicate/re-add the timer                   | Cancellation identity, one-shot removal, idle reset, callback failures, `run-with-timer-check`, and delayed scheduling                                |
| `savehist.mon`              | `timer.mon`; symbol cells, output ports, file load, format                   | Output-port and savehist restoration gates belong to the integrated host packet                                                                                                       | Durable save/load round trips, additional variables, autosave deadlines, and hook cancellation must be proved; loading alone never proves persistence |
| `rainbow-delimiters.mon`    | text properties, post-command hooks, Tree-sitter face layering               | `tests/mark-scratch-rainbow.sh`: nested depth faces, disable, syntax-overlay preservation, delimiter motion                                                                           | Per-buffer isolation, mismatch depths, comments/strings, maximum depth policy, repeated enable and hook lifetime                                      |
| `rainbow-mode.mon`          | text properties, custom faces, luminance, after-change hook                   | `tests/rainbow-mode.mon`: full-token hex faces, WCAG foreground contrast selection, and refresh after edits in a Tree-sitter C buffer                                               | Named HTML/X color recognition remains unimplemented; edit refresh rescans the buffer                                                               |
| `treesit-explorer.mon`      | `derived.mon`, `prog-mode.mon`; native Tree-sitter debug tree                | `tests/treesit-explorer.sh`: C parser, tree buffer, derived mode, controls and node face                                                                                              | Node visit/edit ranges, next/previous, refresh after edits, source buffer death, and quit cleanup                                                     |
| `which-key.mon`             | `timer.mon`; native keymap metadata/popup rendering, faces                   | `tests/which-key.mon`: side window popup, columns, source-buffer dispatch, documentation echo with optional key face (off by default); `tests/which-key-timer.mon`: idle update, visible window cleanup, timer cancellation, nested timer dispatch | Popup behavior across multiple frames/windows and repeated enable                                                                                  |
| `outline.el`, `porg.el`     | `elisp.el`, `font-lock.el`, `org-faces.el`; overlays, `fontify.c`             | `tests/emacs/outline.el`, `tests/isearch-invisible.el` |
| `profiler.el`               | `profiler-native.el`; `profiler_native.c`, allocation hooks of monadc        | `tests/emacs/profiler.el`, `tests/profiler-api.mon` |
| `tutorial.el`               | `button.el`, `tutorial-look.el`; `etc/tutorials`                             | `tests/emacs/tutorial.el`, `tests/tutorial-buttons.el` |
| `backtrace.el`              | `condition.c`, `lisp.c`; `display-buffer`                                    | `tests/interactive-error.mon`, `tests/backtrace-selection.sh` |
| `progmodes/c-mode.mon`      | `prog-mode.mon`; C Tree-sitter grammar and query                             | Library fixture: command, mode/name and tab width                                                                                                                                     | Query validity, representative syntax faces, edits, parser lifetime                                                                                   |
| `progmodes/json-mode.mon`   | `prog-mode.mon`; JSON grammar/query                                          | Library fixture: command and mode/name                                                                                                                                                | Query validity, representative syntax faces, edits, tab width, parser lifetime                                                                        |
| `progmodes/monad-mode.mon`  | `prog-mode.mon`; Monad grammar/query                                         | Library fixture: command and mode/name                                                                                                                                                | Query validity, representative syntax faces, edits, tab width, parser lifetime                                                                        |
| `progmodes/python-mode.mon` | `prog-mode.mon`; Python grammar/query                                        | Library fixture: command and mode/name                                                                                                                                                | Query validity, representative syntax faces, edits, tab width, parser lifetime                                                                        |
| `progmodes/rust-mode.mon`   | `prog-mode.mon`; Rust grammar/query                                          | Library fixture: command and mode/name                                                                                                                                                | Query validity, representative syntax faces, edits, tab width, parser lifetime                                                                        |
| `progmodes/scheme-mode.mon` | `prog-mode.mon`; Scheme grammar/query                                        | Library fixture: command, mode/name and tab width                                                                                                                                     | Query validity, representative syntax faces, edits, parser lifetime                                                                                   |
| `progmodes/zig-mode.mon`    | `prog-mode.mon`; Zig grammar/query                                           | Library fixture: command and mode/name                                                                                                                                                | Query validity, representative syntax faces, edits, tab width, parser lifetime                                                                        |

The table describes what each executable assertion actually checks, rather
than assigning PASS to a whole module. A script listed as coverage still needs
the current integrated run recorded below; its mere presence is not a result.
The language mode smoke fixture calls each mode but does not certify every
optional Tree-sitter grammar/query. Native Tree-sitter query diagnostics need
their own asserted failure path; a successful mode-state assertion must not be
interpreted as successful syntax highlighting.

`init.mon` is configuration rather than one of these 31 libraries. It loads
the rainbow and Diredfl modules, installs the editor bindings, selects/stylizes the default
theme, and enables scratch/minor modes. Its observable consumers are covered
by the public interactive/keychord/theme gates, not by a single all-feature
assertion. Theme files under `etc/themes/` have a separate explicit inventory
gate, `sh tests/theme-source-inventory.sh` plus the `tests/all-themes-monad.mon`
behavior fixture. The other `.mon` fixtures under `tests/` are
tests rather than shipped editor features. `scheme.mon` is a legacy source
artifact and is not an alternate evaluator or a completeness certificate.

## Evidence and demonstrated failures

On 2026-10-03, before broadening its assertions,
`sh tests/all-lisp-modules-monad.sh` exited 0 and printed 24 load markers. Its
old final line said "loaded and exercised", even though it only loaded files.
The current command distinguishes load markers from the 15 asserted behavior
markers and preserves a nonzero exit on failure.

The strengthened gate initially failed on a real helper result:

```sh
./glemax --batch \
  --eval '(set-buffer (get-buffer-create "*module-audit*"))' \
  --eval '(insert "one\ntwo\n")' \
  --eval '(goto-char 1)' --eval '(set-mark 5)' \
  --eval '(write (list (point) (mark) (region-beginning) (region-end)))'
```

Observed `(1 5 () 5)`, expected `(1 5 1 5)`. `region-beginning` called the
unavailable `min` spelling. It now uses the inferred `min-int` helper alongside
the existing `max-int`; the regression checks both forward and reversed
regions. Point and mark retain their 0-based values.

After that fix the gate initially stopped at the C mode tab-width assertion.
The default-authority repair advanced it through all seven language modes,
minibuffer and frames. The next regression exposed two issues in
`files.mon`: `set-auto-mode` used a string as a Boolean, and attempted to
invoke a procedure returned inline by `module-ref`. It now checks for a
non-nil match and binds the resolved procedure before calling it. The focused
gate now passes all 24 module loads and 15 behavior markers, including C file
mode selection, key validation, and minor-mode registration/enumeration. The
exact region probe prints `(1 5 1 5)`
and `(5 1 1 5)` for forward and reversed bounds respectively.
`tests/run.sh point` also passed all 52 differential assertions after the
helper repair. Shell syntax checks for both module audit/registry scripts pass.

The expanded module fixture caught and now guards three additional failures:

- A typed `String -> Symbol` wrapper around `string->symbol` returned a symbol
  named by byte `0x04`. Closure-ABI entry now unboxes `String` and `Path`
  parameters before binding them, and the editor image publishes exact
  `String -> Symbol` / `Symbol -> String` host signatures. The Monad fixture
  checks the typed result name.
- `minor-mode-list` used polymorphic `map car` over its dynamic registry and
  returned an empty list even though the alist was populated. It now walks the
  entries explicitly; the fixture checks a fresh registration, both migrated
  registrations, symbol identity, and lighter metadata.
- The former `key-strip-modifiers "C-M-a"` and malformed/valid
  `key-valid?` failures are now covered by the keymap assertions in the same
  fixture and pass in the current focused gate.
- Earlier, after `(c-mode)`, the image's `tab-width`/`variable-ref` was `4`, while
  `(buffer-local-value 'tab-width (current-buffer))` still returned `8`.
  The same invocation printed `treesit: query error at 7: 1`; mode metadata
  initialization therefore cannot be used as proof that C highlighting works.

Source inspection also reveals functionality that load-only checks miss:
`minor-mode.mon` no longer defines the old general `define-minor-mode` macro,
and its generic enable helper deliberately does not evaluate a raw legacy body.
The timer regression now proves a nested handler cannot fire the same repeating
timer twice, and that which-key displays then removes its popup window when
disabled. The which-key action regression resolves a rendered binding to its
interactive command and proves it runs once in the original source buffer.

The focused module gate is green on 2026-10-04. This audit does not claim full
Guile-era feature parity, GUI parity, or a general speed advantage. Broader
public `make test` remains separately tracked because it has unrelated known
failures; the module gate does not suppress them.
