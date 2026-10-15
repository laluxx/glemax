#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
legacy_ext=".$(printf 's%cm' c)"

if find "$root" -path "$root/.git" -prune -o -type f -name "*$legacy_ext" -print -quit | grep -q .; then
    echo "mon-source-purity: Scheme source files remain" >&2
    find "$root" -path "$root/.git" -prune -o -type f -name "*$legacy_ext" -print >&2
    exit 1
fi

if ! grep -Eq 'init\\.mon|/\\*.*Monad|Monad' "$root/src/lisp.c"; then
    echo "mon-source-purity: lisp.c does not advertise the Monad loader" >&2
    exit 1
fi

if grep -Fq "$legacy_ext" "$root/src/lisp.c"; then
    echo "mon-source-purity: lisp.c still references Scheme source files" >&2
    exit 1
fi

echo "mon-source-purity: ok"
