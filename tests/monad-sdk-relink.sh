#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"
# -W simulates a changed SDK archive without modifying user files.
sdk_root=${MONADC_ROOT:-../monadc}
output=$(make -n -W "$sdk_root/build/lib/libmonad-compiler.a" glemax)
if ! printf '%s\n' "$output" | grep -q -- '-o glemax'; then
    echo 'FAIL: a changed Monad compiler archive does not relink Glemax' >&2
    exit 1
fi
echo 'ok: updated Monad SDK artifacts relink the public editor'
