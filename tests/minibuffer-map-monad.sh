#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

# The batch path verifies that M-x still reaches the minibuffer reader and
# emits its prompt.  The native interactive map is what makes TAB invoke
# completion in the graphical path instead of global self-insert.
output=$(printf '\n' | "$root/glemax" --batch \
    --eval '(execute-extended-command)' 2>&1 || true)

if ! printf '%s\n' "$output" | grep -q 'M-x '; then
    printf '%s\n' "$output" >&2
    echo 'M-x did not render its minibuffer prompt' >&2
    exit 1
fi

if printf '%s\n' "$output" | grep -q 'Symbols not found\|JIT session error'; then
    printf '%s\n' "$output" >&2
    echo 'M-x still depends on unavailable legacy symbols' >&2
    exit 1
fi

echo 'ok: M-x reaches the native minibuffer prompt'
