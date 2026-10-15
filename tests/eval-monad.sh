#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
stdout=$(mktemp "${TMPDIR:-/tmp}/glemax-eval-stdout.XXXXXX")
stderr=$(mktemp "${TMPDIR:-/tmp}/glemax-eval-stderr.XXXXXX")
eval_expression_stdout=
eval_expression_stderr=
eval_definition_stdout=
eval_definition_stderr=
trap 'rm -f "$stdout" "$stderr" "$eval_expression_stdout" "$eval_expression_stderr" "$eval_definition_stdout" "$eval_definition_stderr"' EXIT INT TERM

"$root/glemax" --batch \
    --eval '(primitive-load "init.mon")' \
    --eval '(scratch-buffer)' \
    --eval '(insert "(+ 1 2)")' \
    --eval '(keychord-process-key "C-x C-e")' >"$stdout" 2>"$stderr"

if [ -s "$stdout" ]; then
    echo 'C-x C-e leaked the evaluated value to stdout' >&2
    cat "$stdout" >&2
    exit 1
fi

if ! grep -qx '3' "$stderr"; then
    echo 'C-x C-e did not put the evaluated value in the echo/message path' >&2
    cat "$stderr" >&2
    exit 1
fi

if grep -q 'Monad evaluation failed\|wrong argument type' "$stderr"; then
    cat "$stderr" >&2
    echo 'C-x C-e did not reach the persistent Monad evaluator' >&2
    exit 1
fi

echo 'ok: C-x C-e evaluates through the persistent Monad image'

eval_expression_stdout=$(mktemp "${TMPDIR:-/tmp}/glemax-eval-expression-stdout.XXXXXX")
eval_expression_stderr=$(mktemp "${TMPDIR:-/tmp}/glemax-eval-expression-stderr.XXXXXX")
printf '(+ 1 2)\n' | "$root/glemax" --batch \
    --eval '(primitive-load "init.mon")' \
    --eval '(keychord-process-key "M-:")' >"$eval_expression_stdout" 2>"$eval_expression_stderr"

if [ "$(cat "$eval_expression_stdout")" != 'Eval: ' ]; then
    echo 'M-: wrote its evaluation result to stdout or lost its prompt' >&2
    cat "$eval_expression_stdout" >&2
    exit 1
fi
if ! grep -qx '3' "$eval_expression_stderr"; then
    echo 'M-: did not display the Monad result through the message path' >&2
    cat "$eval_expression_stderr" >&2
    exit 1
fi
if grep -q '()\|Monad evaluation failed\|wrong argument type' "$eval_expression_stderr"; then
    cat "$eval_expression_stderr" >&2
    echo 'M-: returned the old empty value or failed in the evaluator' >&2
    exit 1
fi

echo 'ok: M-: displays its persistent Monad result without stdout leakage'

eval_definition_stdout=$(mktemp "${TMPDIR:-/tmp}/glemax-eval-definition-stdout.XXXXXX")
eval_definition_stderr=$(mktemp "${TMPDIR:-/tmp}/glemax-eval-definition-stderr.XXXXXX")
printf '(define eval-expression-binding 3)\neval-expression-binding\n' |
    "$root/glemax" --batch \
        --eval '(primitive-load "init.mon")' \
        --eval '(keychord-process-key "M-:")' \
        --eval '(keychord-process-key "M-:")' \
        >"$eval_definition_stdout" 2>"$eval_definition_stderr"

if ! grep -q '3' "$eval_definition_stderr"; then
    echo 'M-: did not preserve and read back its top-level definition' >&2
    cat "$eval_definition_stderr" >&2
    exit 1
fi
if grep -q '3' "$eval_definition_stdout"; then
    echo 'M-: leaked a top-level evaluation result to stdout' >&2
    cat "$eval_definition_stdout" >&2
    exit 1
fi
echo 'ok: M-: preserves sequential top-level definitions'
