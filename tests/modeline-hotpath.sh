#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
source="$root/src/modeline.c"

# The Monad object-space accessors return owned references.  The modeline is
# rendered every frame, so its immutable list walk must use the borrowed ABI;
# accidentally reintroducing lisp_car/lisp_cdr here recreates a per-frame
# retain/release and allocation storm.
if ! grep -q 'lisp_car_borrowed' "$source" ||
   ! grep -q 'lisp_cdr_borrowed' "$source"; then
    echo "FAIL: modeline list walk is not using borrowed pair access"
    exit 1
fi
if grep -Eq 'lisp_(car|cdr)\(list\)' "$source"; then
    echo "FAIL: modeline list walk reintroduced owned pair access"
    exit 1
fi

echo "ok: modeline list traversal uses the zero-retain embedding ABI"
