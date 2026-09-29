# Differential test suite

Runs each test case under both glemax and GNU Emacs and diffs the
results. Glemax is meant to be bug-compatible with Emacs, so the
reference is `emacs --batch`, not a set of hand-written expectations.

```sh
make test                 # all cases
tests/run.sh point        # one case
tests/run.sh point words  # several
```

Requires `emacs` on `PATH` (override with `EMACS_BIN=`). Set
`GLEMAX_BIN=` to test a different build, e.g. the sanitizer build:

```sh
GLEMAX_BIN=./glemax_asan tests/run.sh point
```

## Layout

| path | role |
| --- | --- |
| `run.sh` | runner; diffs the two implementations |
| `gx` | quiet one-off expression probe |
| `gq` | quiet one-off probe, prints only the result line |
| `prelude.scm` / `prelude.el` | reporting + coordinate adapter |
| `cases/<name>.scm` / `.el` | one case, mirrored in both dialects |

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
index base itself is asserted in `cases/indexing.scm`.

## Reports vs assertions

Most cases are **assertions**: glemax must match Emacs byte for byte,
and any difference fails `make test`. That is where new cases belong.

Two cases are **surveys** — they report a difference rather than
asserting it, so they can never pass and are listed in
`report-only.txt`:

| case | reports |
| --- | --- |
| `api-present` | which builtins are bound |
| `indexing` | 0- vs 1-based positions |

A survey's diff is still printed, just not counted as a failure. If one
starts matching, the runner reports `XPASS` and asks for the entry to be
removed, so the list cannot quietly outlive its purpose.

Right now `make test` fails on four cases — `point`, `words`,
`prefix-arg`, `api-arity` — which is the suite working as intended. The
bugs behind them are written up below. `smoke` passing is the
counterweight: it shows a green result is reachable, so the reds are real
and not a broken harness.

## Cases

| case | what it covers |
| --- | --- |
| `smoke` | harness self-check; must stay green |
| `point` | point arithmetic, line queries, insert/delete-region, mark, empty buffers |
| `words` | word/sexp/paragraph motion, word case commands, transpose |
| `prefix-arg` | the universal-argument consumption contract |
| `api-arity` | builtin signatures (probe at 0 and 2 args) |
| `api-present` | which builtins are bound at all (survey) |
| `indexing` | 0- vs 1-based positions (survey) |

## Notes for anyone extending this

- `reset!` clears `prefix-arg` as well as the buffer. This is load-bearing
  while [the prefix-arg bug](#1-the-prefix-argument-is-never-consumed) is
  open: without it a single prefixed command leaks into every later
  `insert` in the file and masks the behaviour under test.
- Anything that reads stdin blocks under `--batch`. `goto-char` with no
  argument falls through to `read-from-minibuffer`, so it is excluded
  from the arity probe; the runner also redirects stdin from `/dev/null`.
- Probe commands against a **non-empty** buffer. `forward-char`,
  `kill-line` and `yank` signal for reasons unrelated to arity when the
  buffer is empty, which shows up as a phantom arity difference.
- Guard operations Emacs is allowed to signal on with `attempt`, or the
  Emacs run aborts and every later assertion goes unreported.
- The `name =>` labels in a `.scm`/`.el` pair must match **exactly** —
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
- glemax does boot Vulkan even for `--batch`, but startup turns out to be
  cheap: the full suite runs in about 15s, so a normal timeout is fine.
  Renderer chatter is still interleaved on stdout, which is what the
  marker-based `extract()` in `run.sh` exists to strip.

# Findings

Ordered by severity. All are reproducible with the cases above.

## 1. The prefix argument is never consumed

**`tests/cases/prefix-arg.scm` — 7 assertions, 7 differ.**

In Emacs, a command that reads the universal argument sets `prefix-arg`
to `nil` afterwards. Glemax never does.

The mechanism is the command wrapper at `lisp.c:835`:

```c
#define DEFINE_SCM_COMMAND(scm_name, c_func, doc_string)      \
    static SCM scm_name(SCM arg) {                            \
        if (!SCM_UNBNDP(arg)) {                               \
            ...
            set_prefix_arg(scm_to_int(arg));                  \
        }                                                     \
        c_func();                                             \
        return SCM_UNSPECIFIED;                               \
    }
```

It **sets** `prefix_arg` from the argument and then runs the command —
but never clears it afterwards. Meanwhile 56 `get_prefix_arg()` call
sites across six files (`edit.c` 39, `wm.c` 7, `buffer.c` 5, `lisp.c` 2,
`main.c` 2, `minibuf.c` 1) read that global. So whatever the last
prefixed command left behind is still there for the next one.

Two things then go wrong, and they compound:

1. `insert()` reads the global prefix argument and repeats the inserted
   text that many times (`edit.c:107`):
   ```c
   int arg = get_prefix_arg();
   int insert_count = (arg == 0) ? 1 : abs(arg);
   ```
   In Emacs, `insert` ignores the global prefix argument entirely —
   repetition belongs to `self-insert-command`. So glemax's `insert` is
   wrong on its own, independent of the leak.

2. Because the argument is never cleared, a prefixed motion command
   poisons every later insert in the session.

Minimal repro — `(goto-char 0)` between the two is what makes it
unmistakable, since it rules out position as a factor:

```
$ glemax --batch \
    --eval '(insert "abcdef")' --eval '(goto-char 0)' \
    --eval '(forward-char 3)'  --eval '(insert "Q")' \
    --eval '(display (buffer-substring 0 (point-max)))'
abcQQQdef          <- three Q's
```

```
$ emacs --batch --eval '(progn (insert "abcdef") (goto-char 1)
                           (forward-char 3) (insert "Q")
                           (princ (buffer-string)))'
abcQdef
```

The count equals the prefix argument, and it persists across later point
movement:

| sequence | glemax | emacs |
| --- | --- | --- |
| `forward-char 3`, `insert "Q"` | `abcQQQdef` | `abcQdef` |
| `forward-char 5`, `insert "Q"` | `abcdeQQQQQf` | `abcdeQf` |
| `forward-char 3`, `goto-char 0`, `insert "Q"` | `QQQabcdef` | `Qabcdef` |
| `forward-char 3`, `insert "Q"`, `insert "R"` | `abcQQQRRRdef` | `abcQRdef` |

In the full `point` case this leak made a `forward-char 100` cause every
subsequent `insert` to run 100 times, which is why that file's later
assertions were wrong before `reset!` was taught to clear the argument.

**Impact:** high. Any keybinding with a prefix argument corrupts the
buffer, and the corruption is silent and cumulative.

**Suggested fix.** The wrapper is the right choke point — one place
covers every command, and 56 call sites should not each be patched:

```c
        c_func();
        set_prefix_arg(1);   /* or 0 -- but pick one and document it */
```

Separately, move the repeat behaviour out of `insert()` and into
`self_insert_command()`, where Emacs has it. Fixing only the reset would
stop the *leak* but leave `insert` still honouring a global argument it
should ignore; fixing only `insert` would leave the leak for the other 55
readers. Both are needed, and `tests/cases/prefix-arg.scm` should go green
only when both are done.

## 2. `delete-region` and `kill-region` have different signatures

**`tests/cases/api-arity.scm`.**

| | emacs | glemax |
| --- | --- | --- |
| `delete-region` | `(BEG END)` | no arguments; deletes the active region |
| `kill-region` | `(BEG END)` | no arguments |

Glemax's version is `edit.c:1622`, which reads `current_buffer->region`
and refuses when no mark is set. In Emacs both take explicit bounds and
work with no mark at all.

This is a naming collision, not a missing feature: glemax's
`delete-region` behaves like Emacs's `delete-region` *called on the
region*, which is what `kill-region` would mean. Code ported from
Elisp that calls `(delete-region (region-beginning) (region-end))` will
not run.

**Suggested fix.** Give it the Emacs signature and rename the
region-based one, or add `delete-region*` for the region form.

## 3. Out-of-range motion clamps instead of signalling

**`tests/cases/point.scm` — 5 assertions, 5 differ.**

Emacs signals `args-out-of-range`; glemax silently clamps to
`point-min`/`point-max` and calls `message()`.

| call, from point 1 of `"abcdef"` | emacs | glemax |
| --- | --- | --- |
| `forward-char 100` | signals | clamps to 7 |
| `backward-char 100` | signals | clamps to 1 |
| `forward-char -2` | signals | clamps to 1 |
| `forward-char 1`, empty buffer | signals | clamps to 1 |

`move_point` (`buffer.c:438`) hardcodes the clamping. The clamping
itself matches Emacs's *interactive* behaviour, so the likely intent was
to mirror what a keypress does — but then the non-interactive path
should signal, as Emacs's does.

**Impact:** medium. Silent clamping hides buffer-shape bugs from Scheme
code; an off-by-one in a port will not announce itself.

## 4. `forward-word` uses a different word syntax than Emacs

**`tests/cases/words.scm` — 1 of 34 assertions differs.**

Over `"foo bar-baz qux  (parens) end."`, the sixth `forward-word` lands
on 31 (end of buffer) in glemax and 30 in Emacs. Emacs stops at the `.`
because it is punctuation and derives word syntax from the syntax table;
glemax appears to consume `".end"` as one word.

Every other word, sexp, and paragraph motion assertion in that case
matches, so this is narrow — but it means word motion is not yet
syntax-table driven.

## 5. Buffer positions are 0-based

**`tests/cases/indexing.scm` — 8 assertions, 6 differ.**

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

## 6. `length` is list-only, not polymorphic

**Found while writing `smoke`; not covered by a dedicated case yet.**

In Elisp, `length` accepts strings, lists, vectors and buffers. In glemax
it is Guile's `length`, which takes lists only:

```
$ glemax --batch --eval '(display (length "hello"))'
ERROR: In procedure length: Wrong type argument in position 1: "hello"
$ emacs --batch -Q --eval '(princ (length "hello"))'
5
```

`(length "string")` is idiomatic in ported Elisp, so this fails loudly on
first use rather than subtly. `string-length` is the glemax spelling.

**Impact:** low, but it is a systematic difference in the standard
library's type discipline, not a missing function, and it will recur
across a whole port rather than at one call site. Worth deciding
deliberately: either wrap the primitives, or document the divergence
loudly in the README's compatibility section.

## 7. 14 editing builtins are not bound

**`tests/cases/api-present.scm`** probes 82 names. 20 assertions differ.
Of those, 6 are the documented renames (`bobp`/`eobp`/`bolp`/`eolp` →
`bob?`/`eob?`/`bol?`/`eol?`, `set-face-foreground`/`-background` →
`...!`), leaving **14 glemax has not implemented**:

```
forward-word-strictly   backward-word-strictly   transpose-lines
indent-region           upcase-region            downcase-region
sort-lines              join-line                fill-paragraph
indent-for-tab-command  yank-pop                 rename-buffer
search-forward          re-search-forward
```

Three names read `no` on *both* sides and so are not counted above:
`beginning-of-paragraph` and `end-of-paragraph` are not functions in
Emacs either, and `define-face` is a macro, which the `fboundp` probe
cannot see. If macro coverage matters later, the probe needs to check
`macroboundp` too.

`search-forward` / `re-search-forward` are the notable ones. Glemax has
`isearch-forward` (interactive), but no non-interactive search primitive
— and that is hard to do without from Scheme.

## Harness notes, in case they look like glemax bugs

- `(newline)` is a no-op in glemax under `--batch`; the prelude writes
  `"\n"` explicitly.
- glemax aborts the whole `--batch` run on an uncaught Scheme error, and
  buffered stdout is lost with it. The prelude calls `force-output` after
  every assertion so a late failure still shows the earlier passes.
- glemax rejects `set!` with "Use setq, not set!".
- `princ` is not bound; use `display`.
- `load` needs an absolute path.
