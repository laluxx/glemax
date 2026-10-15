#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$("${GLEMAX_BIN:-$root/glemax}" --batch \
  --eval '(write (key-valid? "C-x C-f"))' \
  --eval '(display ":")' \
  --eval '(write (match:substring (string-match "(a)?(b)" "b") 2))')
test "$output" = 't:"b"' || {
    printf 'key-validation: expected t:"b", got %s\n' "$output" >&2
    exit 1
}
printf '%s\n' 'ok: optional regex captures retain later group indexes and key validation'
