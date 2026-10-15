#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT HUP INT TERM
mkdir -p "$tmp/tree/subdir" "$tmp/tree/future"
printf 'ordinary\n' >"$tmp/tree/readable.el"
printf 'archive\n' >"$tmp/tree/archive.zip"
printf 'executable\n' >"$tmp/tree/run"
printf 'nested\n' >"$tmp/tree/subdir/nested.txt"
chmod 755 "$tmp/tree/run"
ln -s readable.el "$tmp/tree/linked"

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/lisp/minor-mode.mon\")" \
  --eval "(primitive-load \"$root/lisp/derived.mon\")" \
  --eval "(primitive-load \"$root/lisp/dired.mon\")" \
  --eval "(primitive-load \"$root/lisp/diredfl.mon\")" \
  --eval "(define diredfl-test-directory \"$tmp/tree\")" \
  --eval '(setq dired-listing-switches "-alF")' \
  --load "$root/tests/diredfl.mon"
