#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

mark_output=$(
  "$root/glemax" --batch \
    --eval '(primitive-load "init.mon")' \
    --eval '(setq transient-mark-mode True)' \
    --eval '(insert "abc")' \
    --eval '(keychord-process-key "C-x h")' \
    --eval '(display (mark))' 2>&1
)
printf '%s\n' "$mark_output" | grep -Eq 'Mark activated|3'

file_output=$(printf '/tmp/glemax-cx-f-regression\n/tmp/glemax-cx-f-regression-again\n' |
  timeout 180 "$root/glemax" --batch \
    --eval '(primitive-load "init.mon")' \
    --eval '(keychord-process-key "C-x C-f")' \
    --eval '(keychord-process-key "C-x C-f")' 2>&1)
if printf '%s\n' "$file_output" | grep -q 'wrong-number-of-args'; then
    printf '%s\n' "$file_output" >&2
    exit 1
fi

echo "ok: interactive dispatch regressions"
