#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$("$root/glemax" --batch \
  --eval '(keychord-process-key "M-x")' 2>&1)

if printf '%s\n' "$output" | grep -q 'JIT session error\|Symbols not found'; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'M-x still depends on missing legacy module symbols' >&2
    exit 1
fi

printf '%s\n' 'ok: M-x completion uses the native Monad definition index'
