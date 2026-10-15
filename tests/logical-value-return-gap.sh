#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"
output=$("${GLEMAX_BIN:-$root/glemax}" --batch \
  --load "$root/tests/logical-value-return-gap.mon" 2>&1)
expected='or:42
and:42'
if [ "$output" != "$expected" ]; then
  printf 'logical-value-return-gap: expected selected Int operands, got\n%s\n' "$output" >&2
  exit 1
fi
printf '%s\n' 'ok: logical forms return their selected operands'
