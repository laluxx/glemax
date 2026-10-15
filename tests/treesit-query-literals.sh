#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"
# The compiler regression proves exact literal bytes. This integration check
# also feeds the shipped multiline C query to the actual grammar, not a mock.
output=$("${GLEMAX_BIN:-$root/glemax}" --batch \
  --eval '(write (and (treesit-language-available? '\''c) (treesit-parser-create '\''c) (treesit-set-highlight-query! c-treesit-highlight-query)))' 2>&1)
test "$output" = t || {
  printf 'treesit-query-literals: expected successful C query compilation, got %s\n' "$output" >&2
  exit 1
}
printf '%s\n' 'ok: shipped multiline C highlight query compiles without injected source markers'
