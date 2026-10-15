#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
expected_count=23
actual_count=$(find "$root/etc/themes" -maxdepth 1 -type f -name '*.mon' -print | wc -l | tr -d ' ')
if [ "$actual_count" -ne "$expected_count" ]; then
    printf 'theme-source-inventory: expected %s Monad themes, found %s\n' \
        "$expected_count" "$actual_count" >&2
    exit 1
fi

if rg -n 'False[0-9A-Fa-f]|"#[0-9A-Fa-f]{1,5}"' "$root/etc/themes"; then
    printf '%s\n' 'theme-source-inventory: malformed migrated color literal found' >&2
    exit 1
fi

printf 'ok: found %s well-formed Monad theme sources\n' "$expected_count"
