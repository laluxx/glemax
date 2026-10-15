#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"

if find . -maxdepth 1 -type f \( -name '*.c' -o -name '*.h' -o -name '*.o' -o -name '*.a' \) | grep -q .; then
    echo 'error: implementation/build artifacts leaked into repository root' >&2
    find . -maxdepth 1 -type f \( -name '*.c' -o -name '*.h' -o -name '*.o' -o -name '*.a' \) -print >&2
    exit 1
fi

[ -d src ] && [ -n "$(find src -maxdepth 1 -type f -name '*.c' -print -quit)" ] || {
    echo 'error: src/ does not contain the C implementation' >&2; exit 1;
}
[ -f include/glemax/embed_abi.h ] || {
    echo 'error: public embed ABI header is missing' >&2; exit 1;
}

echo 'ok: source/build/public-header layout contract'
