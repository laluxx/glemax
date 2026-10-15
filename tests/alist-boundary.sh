#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}
proper=$("$bin" --batch --eval '(write (assq-ref (list (list '\''answer 42)) '\''answer))')
test "$proper" = '(42)' || {
  printf 'alist-boundary: proper cdr expected (42), got %s\n' "$proper" >&2
  exit 1
}
if test "${1:-all}" = proper; then
  printf '%s\n' 'ok: Guile alist/key order and proper association cdr'
  exit 0
fi
output=$("${GLEMAX_BIN:-$root/glemax}" --batch \
  --eval '(write (assq-ref (acons '\''answer 42 nil) '\''answer))' \
  --eval '(display ":")' \
  --eval '(write (assq-ref (list (list '\''answer 42)) '\''answer))' \
  --eval '(display ":")' \
  --eval '(write (cdr (car (acons '\''answer "value" nil))))')
test "$output" = '42:(42):"value"' || {
  printf 'alist-boundary: expected 42:(42):"value", got %s\n' "$output" >&2
  exit 1
}
printf '%s\n' 'ok: Guile alist/key order, proper and dotted alist values'
