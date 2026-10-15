#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$($root/glemax --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval "(primitive-load \"$root/tests/module-load-diagnostics.mon\")" 2>&1)

case "$output" in
  *"Monad module load failed"*"tests/fixtures/module-load-failure.mon"*"module-load-message-present-with-diagnostic"*)
    echo "ok: failed Monad modules are styled and logged to *Messages*"
    ;;
  *)
    printf '%s\n' "$output" >&2
    echo "module-load-diagnostics did not produce the expected styled message" >&2
    exit 1
    ;;
esac
