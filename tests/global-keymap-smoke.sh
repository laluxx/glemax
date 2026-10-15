#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$($root/glemax --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval "(primitive-load \"$root/tests/global-keymap-smoke.mon\")" 2>&1)

case "$output" in
  *"Monad command error"*|*"wrong-number-of-args"*|*"wrong argument type"*|*"runtime crash"*|*"SIGSEGV"*)
    printf '%s\n' "$output" >&2
    echo 'global keymap smoke found a command-dispatch failure' >&2
    exit 1
    ;;
esac

echo 'ok: non-interactive global keymap bindings dispatch through Monad'
